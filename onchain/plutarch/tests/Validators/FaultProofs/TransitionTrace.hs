{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential tests against @onchain/aiken/plutus.json@ for all 25
@fraud_proofs/transition_trace@ validators (50 handlers: 9 spend validators
plus 16 withdraw yields).
-}
module Validators.FaultProofs.TransitionTrace (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Kernels.LoProof1Model (
  SeqM (..),
  SumM (..),
  assetLeafHashM,
  boundedItemCommitmentM,
  cborBytes,
  cborUint,
  emptyListSeqM,
  emptyPairSeqM,
  encodeRawItemM,
  mapSumM,
  mkScanCtrl,
  mkValueCtrl,
  peaksOfM,
  sumD,
 )
import Kernels.NativeTxSupport (walkCheckpoint, walkDigest)
import Midgard.FaultProof.TransitionTrace.Proof (
  depositProjectionRole,
  depositReplayRole,
  forcedEventYieldRole,
  l1EventYieldRole,
  l2OpenRole,
  l2ReplayRole,
 )
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  OutputDatum (..),
  PubKeyHash (..),
  ScriptContext,
  ScriptHash (..),
  ScriptPurpose (..),
  StakingCredential (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef,
  toBuiltin,
  toData,
 )
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated, preprodScripts, units)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Roles (..),
  cancelCases,
  inline,
  none,
  ownRef,
  prover,
  purposeCases,
  refAt,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture (
  BodySpec (..),
  TxFixture (..),
  baseBody,
  inputItem,
  mkTxFixture,
 )
import Validators.FaultProofs.TransitionTraceModel

-- Parameter helpers -----------------------------------------------------------

symBytes :: CurrencySymbol -> ByteString
symBytes (CurrencySymbol s) = Builtins.fromBuiltin s

directParamsOf :: CurrencySymbol -> [Data]
directParamsOf tp = [B (symBytes tp), B (symBytes ttRoles.proofPolicy), toData ttRoles.proofAddress]

directParams :: [Data]
directParams = directParamsOf ttRoles.threadPolicy

routeParamsOf :: CurrencySymbol -> [Data]
routeParamsOf tp = [List (B <$> finalHashes), B (symBytes tp)]

routeParams :: [Data]
routeParams = routeParamsOf ttRoles.threadPolicy

accTxParamsOf :: CurrencySymbol -> [Data]
accTxParamsOf tp = [B (symBytes tp), B (symBytes ttRoles.proofPolicy), toData ttRoles.proofAddress, B authPolicy]

accTxParams :: [Data]
accTxParams = accTxParamsOf ttRoles.threadPolicy

depV1ParamsOf :: CurrencySymbol -> [Data]
depV1ParamsOf tp = [B (symBytes tp), B (symBytes ttRoles.proofPolicy), toData ttRoles.proofAddress, B authPolicy, B hubHash]

depV1Params :: [Data]
depV1Params = depV1ParamsOf ttRoles.threadPolicy

l1EvV1Params :: [Data]
l1EvV1Params = depV1Params

timingParams :: [Data]
timingParams =
  [ B dispatcherHash
  , B (symBytes ttRoles.threadPolicy)
  , B hubHash
  , toData retAddr
  , toData retAddr
  , I 512
  , I 5000
  ]

forcedTimingParams :: [Data]
forcedTimingParams = [B dispatcherHash, B (symBytes ttRoles.threadPolicy), B hubHash]

dispParam :: [Data]
dispParam = [B dispatcherHash]

l2CertParams :: [Data]
l2CertParams = [B dispatcherHash, B authPolicy]

l2OutStepParams :: [Data]
l2OutStepParams = [B dispatcherHash, B authPolicy, B descVerHash, B sumVerHash]

depProjParams :: [Data]
depProjParams = [B dispatcherHash, B hubHash, toData retAddr, I 512, I 5000]

-- Helper to build a finalizing spend tx for direct final_v1 validators --------

directFinalizeTx :: Data -> Data -> Tx
directFinalizeTx hdr fault =
  let name = threadNameForHdr hdr
      proof = Constr 0 [B (blake224 (serialise hdr)), hdr, fault]
      datum = stepDatum (some proof)
   in emptyTx
        { inputs = [threadInAt ownHash name datum]
        , outputs = [proofOut name]
        , mint =
            [ (ttRoles.threadPolicy, tn name, -1)
            , (ttRoles.proofPolicy, tn name, 1)
            ]
        , redeemers =
            [ (Minting ttRoles.threadPolicy, Constr 1 [B name])
            , (Minting ttRoles.proofPolicy, Constr 0 [B name, I 0])
            ]
        }

directRed :: Tx -> Data
directRed tx =
  Constr
    1
    [ Constr
        0
        [ I (inputAt tx)
        , I (outIdx ttRoles.proofAddress tx)
        , I 0
        , I (redeemerAt tx (Minting ttRoles.proofPolicy))
        ]
    ]

directRedTrailing :: Tx -> Data
directRedTrailing tx =
  Constr
    1
    [ Constr
        0
        [ I (inputAt tx)
        , I (outIdx ttRoles.proofAddress tx)
        , I 0
        , I (redeemerAt tx (Minting ttRoles.proofPolicy))
        , I 999
        ]
    ]

addSibling :: ByteString -> Tx -> Tx
addSibling name tx =
  let sibRef = refAt 0x99 0
      sib = TxInInfo sibRef (TxOut (scriptAddress ownHash) (value 2_000_000 [(ttRoles.threadPolicy, tn name, 1)]) (inline (stepDatum none)) Nothing)
   in tx {inputs = sib : tx.inputs}

d1Note, d2Note :: String
d1Note = "D1: trailing field on Continue Args is unread"
d2Note = "D2: threads of one name spent together are all satisfied by one burn/finalization (lib/midgard/fraud-proofs/common.ak:979; PORT-STATE, Aiken defects)"

spendGroup :: Ledger -> Text -> (CurrencySymbol -> [Data]) -> Data -> [Case] -> TestTree
spendGroup ledger baseTitle mkPs sampleState cases =
  testGroup
    (Text.unpack baseTitle)
    [ differentialPort ledger (baseTitle <> ".spend") (cases <> cancelCases mkPs ownHash sampleState)
    , differentialPort ledger (baseTitle <> ".else") (purposeCases (mkPs ttRoles.threadPolicy))
    ]

yieldGroup :: Ledger -> Text -> [Data] -> [Case] -> TestTree
yieldGroup ledger baseTitle ps cases =
  testGroup
    (Text.unpack baseTitle)
    [ differentialPort ledger (baseTitle <> ".withdraw") cases
    , differentialPort ledger (baseTitle <> ".else") (mkElseCases ps)
    ]

-- =============================================================================
-- 1. control_v1.main

controlTests :: Ledger -> TestTree
controlTests ledger =
  let -- TraceBoundaryFault (TraceStart: pre_utxos_root mismatch)
      evKey0 = Constr 0 [wdrIdAuth]
      step0 = mkStep 0 evKey0 0 (h32 0xaa) emptyRoot 0 0
      tPhas = mkSingleLeafPair (serialise (I 0)) (serialise step0)
      tRoot = countedRoot 4 tPhas 1
      hdrBound = mkHeader defaultHdrCfg {hcTraceRoot = tRoot, hcWdCnt = 1}
      tp0 = mkRootMem 4 tRoot tPhas 1 (I 0) step0 []
      faultBound = Constr 0 [Constr 0 [], tp0]
      txBound = directFinalizeTx hdrBound faultBound
      -- TraceBoundaryFault negative (matching pre_utxos_root & pre_fees == 0)
      step0Ok = mkStep 0 evKey0 0 emptyRoot emptyRoot 0 0
      tPhasOk = mkSingleLeafPair (serialise (I 0)) (serialise step0Ok)
      tRootOk = countedRoot 4 tPhasOk 1
      hdrBoundOk = mkHeader defaultHdrCfg {hcTraceRoot = tRootOk, hcWdCnt = 1}
      faultBoundOk = Constr 0 [Constr 0 [], mkRootMem 4 tRootOk tPhasOk 1 (I 0) step0Ok []]
      -- TraceLinkFault (2 steps whose post_utxos != next pre_utxos)
      stepL = mkStep 0 evKey0 0 emptyRoot (h32 0x11) 0 0
      stepU = mkStep 1 (Constr 3 [depIdAuth]) 3 (h32 0x22) emptyRoot 0 0
      (tPhas2, pL, pU) = mkTwoLeafRoots (serialise (I 0)) (serialise stepL) (serialise (I 1)) (serialise stepU)
      tRoot2 = countedRoot 4 tPhas2 2
      hdrLink = mkHeader defaultHdrCfg {hcTraceRoot = tRoot2, hcWdCnt = 1, hcDepCnt = 1}
      faultLink = Constr 1 [Constr 0 [mkRootMem 4 tRoot2 tPhas2 2 (I 0) stepL pL, mkRootMem 4 tRoot2 tPhas2 2 (I 1) stepU pU]]
      -- EventToStepMismatch (EventToStepNonMembership on event_to_step tree)
      neighbors = mkBranch64Neighbors 0x22
      nmPhas = mkBranch64NonMemRoot (serialise evKey0) neighbors
      nmRoot = countedRoot 5 nmPhas 1
      hdrE2s = mkHeader defaultHdrCfg {hcTraceRoot = tRoot, hcE2sRoot = nmRoot, hcWdCnt = 1}
      faultE2s = Constr 2 [tp0, Constr 1 [mkRootNonMem 5 nmRoot nmPhas 1 evKey0 (mkBranch64Steps neighbors)]]
      -- Identical trace and mapping. Only the header's phase boundary changes.
      mapping = Constr 0 [I 0, Constr 0 []]
      mappedPhas = mkSingleLeafPair (serialise evKey0) (serialise mapping)
      mappedRoot = countedRoot 5 mappedPhas 1
      mappedFault = Constr 2 [tp0, Constr 0 [mkRootMem 5 mappedRoot mappedPhas 1 evKey0 mapping []]]
      mappedTx wd forced =
        directFinalizeTx (mkHeader defaultHdrCfg {hcTraceRoot = tRoot, hcE2sRoot = mappedRoot, hcWdCnt = wd, hcForcedCnt = forced}) mappedFault
      hdrRc = mkHeader defaultHdrCfg {hcTraceRoot = tRoot, hcWdCnt = 2}
      faultRc = Constr 8 [mkRootCount 4 tRoot tPhas 1]
      shortPhas = BS.take 31 tPhas
      shortRoot = countedRoot 4 shortPhas 1
      shortHdr = mkHeader defaultHdrCfg {hcTraceRoot = shortRoot, hcWdCnt = 2}
      shortFault = Constr 8 [mkRootCount 4 shortRoot shortPhas 1]
      -- Wrong fault tag (DuplicateTraceEvent = 6)
      faultWrong = Constr 6 [tp0, tp0]
   in spendGroup
        ledger
        "fraud_proofs/transition_trace/control_v1.main"
        directParamsOf
        (Constr 0 [B (blake224 (serialise hdrBound)), hdrBound, faultBound])
        [ spendWith directParams "TraceBoundaryFault (TraceStart) accepted" Accept txBound directRed
        , spendWith directParams "TraceBoundaryFault matching start rejected" Reject (directFinalizeTx hdrBoundOk faultBoundOk) directRed
        , spendWith directParams "TraceLinkFault accepted" Accept (directFinalizeTx hdrLink faultLink) directRed
        , spendWith directParams "EventToStepMismatch (non-membership) accepted" Accept (directFinalizeTx hdrE2s faultE2s) directRed
        , spendWith directParams "EventToStepMismatch accepts a mapped step outside the withdrawal phase" Accept (mappedTx 0 1) directRed
        , spendWith directParams "EventToStepMismatch rejects a matching mapped phase" Reject (mappedTx 1 0) directRed
        , spendWith directParams "CountFault rejects matching count" Reject (directFinalizeTx hdrBound faultRc) directRed
        , spendWith directParams "CountFault requires a 32-byte MPF root" Reject (directFinalizeTx shortHdr shortFault) directRed
        , spendWith directParams "CountFault rejects domain 6" Reject (directFinalizeTx hdrRc (Constr 8 [mkRootCount 6 tRoot tPhas 1])) directRed
        , spendWith directParams "CountFault (transition trace) accepted" Accept (directFinalizeTx hdrRc faultRc) directRed
        , spendWith directParams "rejects wrong fault variant" Reject (directFinalizeTx hdrBound faultWrong) directRed
        , spendWith directParams "D1: trailing field on Args" (ShapeOnly d1Note) txBound directRedTrailing
        , spendWith directParams "D2: sibling thread refused" (AikenDefect d2Note) (addSibling (threadNameForHdr hdrBound) txBound) directRed
        ]

-- =============================================================================
-- 2. duplicate_v1.main

duplicateTests :: Ledger -> TestTree
duplicateTests ledger =
  let evKey0 = Constr 0 [wdrIdAuth]
      s0 = mkStep 0 evKey0 0 emptyRoot emptyRoot 0 0
      s1 = mkStep 1 evKey0 0 emptyRoot emptyRoot 0 0
      (tPhas, p0, p1) = mkTwoLeafRoots (serialise (I 0)) (serialise s0) (serialise (I 1)) (serialise s1)
      tRoot = countedRoot 4 tPhas 2
      hdr = mkHeader defaultHdrCfg {hcTraceRoot = tRoot, hcWdCnt = 2}
      tp0 = mkRootMem 4 tRoot tPhas 2 (I 0) s0 p0
      tp1 = mkRootMem 4 tRoot tPhas 2 (I 1) s1 p1
      txOk = directFinalizeTx hdr (Constr 6 [tp0, tp1])
      txSameIdx = directFinalizeTx hdr (Constr 6 [tp0, tp0])
   in spendGroup
        ledger
        "fraud_proofs/transition_trace/duplicate_v1.main"
        directParamsOf
        (Constr 0 [B (blake224 (serialise hdr)), hdr, Constr 6 [tp0, tp1]])
        [ spendWith directParams "DuplicateTraceEvent distinct steps accepted" Accept txOk directRed
        , spendWith directParams "rejects same step index" Reject txSameIdx directRed
        , spendWith directParams "D1: trailing field on Args" (ShapeOnly d1Note) txOk directRedTrailing
        , spendWith directParams "D2: sibling thread refused" (AikenDefect d2Note) (addSibling (threadNameForHdr hdr) txOk) directRed
        ]

-- =============================================================================
-- 3. source_v1.main

sourceTests :: Ledger -> TestTree
sourceTests ledger =
  let evKeyW = Constr 0 [wdrIdAuth]
      vh = blake256 (serialise wdrInfoValid)
      wPhas = mkSingleLeafPair (serialise wdrIdAuth) (serialise wdrInfoValid)
      wRoot = countedRoot 0 wPhas 1
      -- SourceEventMissingTrace (tag 1): source key present in withdrawals_root, absent in event_to_step
      neighbors = mkBranch64Neighbors 0x22
      nmPhas = mkBranch64NonMemRoot (serialise evKeyW) neighbors
      nmRoot = countedRoot 5 nmPhas 1
      hdrMiss = mkHeader defaultHdrCfg {hcWdRoot = wRoot, hcWdCnt = 1, hcE2sRoot = nmRoot}
      skOpen = Constr 0 [wdrIdAuth, B vh, B wPhas, List []]
      e2sNm = mkRootNonMem 5 nmRoot nmPhas 1 evKeyW (mkBranch64Steps neighbors)
      faultMiss = Constr 3 [Constr 1 [skOpen, e2sNm]]
      txMiss = directFinalizeTx hdrMiss faultMiss
      -- SourcePhaseMismatch (tag 2): trace says phase Deposit (3) for Withdrawal source key
      stepBadPh = mkStep 0 evKeyW 3 emptyRoot emptyRoot 0 0
      tPhas = mkSingleLeafPair (serialise (I 0)) (serialise stepBadPh)
      tRoot = countedRoot 4 tPhas 1
      hdrPh = mkHeader defaultHdrCfg {hcWdRoot = wRoot, hcTraceRoot = tRoot, hcWdCnt = 1}
      faultPh = Constr 3 [Constr 2 [mkRootMem 4 tRoot tPhas 1 (I 0) stepBadPh [], skOpen]]
      -- Reject when phase matches
      stepGoodPh = mkStep 0 evKeyW 0 emptyRoot emptyRoot 0 0
      tPhasG = mkSingleLeafPair (serialise (I 0)) (serialise stepGoodPh)
      tRootG = countedRoot 4 tPhasG 1
      hdrGoodPh = mkHeader defaultHdrCfg {hcWdRoot = wRoot, hcTraceRoot = tRootG, hcWdCnt = 1}
      faultGoodPh = Constr 3 [Constr 2 [mkRootMem 4 tRootG tPhasG 1 (I 0) stepGoodPh [], skOpen]]
   in spendGroup
        ledger
        "fraud_proofs/transition_trace/source_v1.main"
        directParamsOf
        (Constr 0 [B (blake224 (serialise hdrMiss)), hdrMiss, faultMiss])
        [ spendWith directParams "SourceEventMissingTrace accepted" Accept txMiss directRed
        , spendWith directParams "SourcePhaseMismatch accepted" Accept (directFinalizeTx hdrPh faultPh) directRed
        , spendWith directParams "SourcePhaseMismatch matching phase rejected" Reject (directFinalizeTx hdrGoodPh faultGoodPh) directRed
        , spendWith directParams "D1: trailing field on Args" (ShapeOnly d1Note) txMiss directRedTrailing
        , spendWith directParams "D2: sibling thread refused" (AikenDefect d2Note) (addSibling (threadNameForHdr hdrMiss) txMiss) directRed
        ]

-- =============================================================================
-- 4. withdrawal_v1.main

withdrawalTests :: Ledger -> TestTree
withdrawalTests ledger =
  let evKeyW = Constr 0 [wdrIdAuth]
      e2sVal = Constr 0 [I 0, Constr 0 []]
      e2sPhas = mkSingleLeafPair (serialise evKeyW) (serialise e2sVal)
      e2sRoot = countedRoot 5 e2sPhas 1
      -- Case A: ValidWithdrawalTransition (deletes sole UTxO -> emptyRoot, but trace claims h32 0x99)
      utxoKey = outrefKey (h32 0x7e) 1
      utxoVal = "desc-bytes"
      prePhas = mkSingleLeafPair utxoKey utxoVal
      stepV = mkStep 0 evKeyW 0 prePhas (h32 0x99) 0 0
      tPhasV = mkSingleLeafPair (serialise (I 0)) (serialise stepV)
      tRootV = countedRoot 4 tPhasV 1
      wPhasV = mkSingleLeafPair (serialise wdrIdAuth) (serialise wdrInfoValid)
      wRootV = countedRoot 0 wPhasV 1
      hdrV = mkHeader defaultHdrCfg {hcPrevUtxos = prePhas, hcWdRoot = wRootV, hcTraceRoot = tRootV, hcE2sRoot = e2sRoot, hcWdCnt = 1}
      delWit = Constr 0 [B utxoKey, B utxoVal, B "", List []]
      faultV =
        Constr
          4
          [ Constr
              0
              [ mkRootMem 4 tRootV tPhasV 1 (I 0) stepV []
              , mkRootMem 5 e2sRoot e2sPhas 1 evKeyW e2sVal []
              , mkRootMem 0 wRootV wPhasV 1 wdrIdAuth wdrInfoValid []
              , delWit
              ]
          ]
      txV = directFinalizeTx hdrV faultV
      -- Case B: InvalidWithdrawalNoOpTransition (invalid withdrawal mutates utxos root)
      stepI = mkStep 0 evKeyW 0 emptyRoot (h32 0x88) 0 0
      tPhasI = mkSingleLeafPair (serialise (I 0)) (serialise stepI)
      tRootI = countedRoot 4 tPhasI 1
      wPhasI = mkSingleLeafPair (serialise wdrIdAuth) (serialise wdrInfoInvalid)
      wRootI = countedRoot 0 wPhasI 1
      hdrI = mkHeader defaultHdrCfg {hcWdRoot = wRootI, hcTraceRoot = tRootI, hcE2sRoot = e2sRoot, hcWdCnt = 1}
      faultI =
        Constr
          4
          [ Constr
              1
              [ mkRootMem 4 tRootI tPhasI 1 (I 0) stepI []
              , mkRootMem 5 e2sRoot e2sPhas 1 evKeyW e2sVal []
              , mkRootMem 0 wRootI wPhasI 1 wdrIdAuth wdrInfoInvalid []
              ]
          ]
      -- Case B2 (P1-7): InvalidWithdrawalNoOpTransition with unchanged root but fee mismatch
      stepIFee = mkStep 0 evKeyW 0 emptyRoot emptyRoot 0 100
      tPhasIFee = mkSingleLeafPair (serialise (I 0)) (serialise stepIFee)
      tRootIFee = countedRoot 4 tPhasIFee 1
      hdrIFee = mkHeader defaultHdrCfg {hcWdRoot = wRootI, hcTraceRoot = tRootIFee, hcE2sRoot = e2sRoot, hcWdCnt = 1}
      faultIFee =
        Constr
          4
          [ Constr
              1
              [ mkRootMem 4 tRootIFee tPhasIFee 1 (I 0) stepIFee []
              , mkRootMem 5 e2sRoot e2sPhas 1 evKeyW e2sVal []
              , mkRootMem 0 wRootI wPhasI 1 wdrIdAuth wdrInfoInvalid []
              ]
          ]
      -- Reject InvalidWithdrawalNoOpTransition when both root and fee are unchanged
      stepINoOp = mkStep 0 evKeyW 0 emptyRoot emptyRoot 0 0
      tPhasINoOp = mkSingleLeafPair (serialise (I 0)) (serialise stepINoOp)
      tRootINoOp = countedRoot 4 tPhasINoOp 1
      hdrINoOp = mkHeader defaultHdrCfg {hcWdRoot = wRootI, hcTraceRoot = tRootINoOp, hcE2sRoot = e2sRoot, hcWdCnt = 1}
      faultINoOp =
        Constr
          4
          [ Constr
              1
              [ mkRootMem 4 tRootINoOp tPhasINoOp 1 (I 0) stepINoOp []
              , mkRootMem 5 e2sRoot e2sPhas 1 evKeyW e2sVal []
              , mkRootMem 0 wRootI wPhasI 1 wdrIdAuth wdrInfoInvalid []
              ]
          ]
      -- Reject when ValidWithdrawalTransition post_utxos_root matches emptyRoot
      stepVOk = mkStep 0 evKeyW 0 prePhas emptyRoot 0 0
      tPhasVOk = mkSingleLeafPair (serialise (I 0)) (serialise stepVOk)
      tRootVOk = countedRoot 4 tPhasVOk 1
      hdrVOk = mkHeader defaultHdrCfg {hcPrevUtxos = prePhas, hcWdRoot = wRootV, hcTraceRoot = tRootVOk, hcE2sRoot = e2sRoot, hcWdCnt = 1}
      faultVOk =
        Constr
          4
          [ Constr
              0
              [ mkRootMem 4 tRootVOk tPhasVOk 1 (I 0) stepVOk []
              , mkRootMem 5 e2sRoot e2sPhas 1 evKeyW e2sVal []
              , mkRootMem 0 wRootV wPhasV 1 wdrIdAuth wdrInfoValid []
              , delWit
              ]
          ]
   in spendGroup
        ledger
        "fraud_proofs/transition_trace/withdrawal_v1.main"
        directParamsOf
        (Constr 0 [B (blake224 (serialise hdrV)), hdrV, faultV])
        [ spendWith directParams "ValidWithdrawalTransition accepted" Accept txV directRed
        , spendWith directParams "InvalidWithdrawalNoOpTransition accepted" Accept (directFinalizeTx hdrI faultI) directRed
        , spendWith directParams "InvalidWithdrawalNoOpTransition fee-only mismatch accepted" Accept (directFinalizeTx hdrIFee faultIFee) directRed
        , spendWith directParams "rejects InvalidWithdrawalNoOpTransition when root and fee match" Reject (directFinalizeTx hdrINoOp faultINoOp) directRed
        , spendWith directParams "rejects ValidWithdrawalTransition when post_root matches" Reject (directFinalizeTx hdrVOk faultVOk) directRed
        , spendWith directParams "D1: trailing field on Args" (ShapeOnly d1Note) txV directRedTrailing
        , spendWith directParams "D2: sibling thread refused" (AikenDefect d2Note) (addSibling (threadNameForHdr hdrV) txV) directRed
        ]

-- =============================================================================
-- 5. forced_v1.main

forcedTests :: Ledger -> TestTree
forcedTests ledger =
  let -- Case A: InvalidForcedTransactionNoOpTransition
      evKeyF = Constr 1 [txOrderIdAuth]
      e2sValF = Constr 0 [I 0, Constr 1 []]
      e2sPhasF = mkSingleLeafPair (serialise evKeyF) (serialise e2sValF)
      e2sRootF = countedRoot 5 e2sPhasF 1
      stepF = mkStep 0 evKeyF 1 emptyRoot (h32 0x77) 0 0
      tPhasF = mkSingleLeafPair (serialise (I 0)) (serialise stepF)
      tRootF = countedRoot 4 tPhasF 1
      fPhasI = mkSingleLeafPair (serialise txOrderIdAuth) (serialise forcedLeafInvalid)
      fRootI = countedRoot 1 fPhasI 1
      hdrF = mkHeader defaultHdrCfg {hcForcedRoot = fRootI, hcTraceRoot = tRootF, hcE2sRoot = e2sRootF, hcForcedCnt = 1}
      faultF =
        Constr
          4
          [ Constr
              2
              [ mkRootMem 4 tRootF tPhasF 1 (I 0) stepF []
              , mkRootMem 5 e2sRootF e2sPhasF 1 evKeyF e2sValF []
              , mkRootMem 1 fRootI fPhasI 1 txOrderIdAuth forcedLeafInvalid []
              ]
          ]
      txF = directFinalizeTx hdrF faultF
      -- Case B: StepFeeFault (NonFeeStepFeeDelta on Withdrawal)
      stepNf = mkStep 0 (Constr 0 [wdrIdAuth]) 0 emptyRoot emptyRoot 0 100
      tPhasNf = mkSingleLeafPair (serialise (I 0)) (serialise stepNf)
      tRootNf = countedRoot 4 tPhasNf 1
      hdrNf = mkHeader defaultHdrCfg {hcTraceRoot = tRootNf, hcWdCnt = 1}
      faultNf = Constr 9 [Constr 0 [mkRootMem 4 tRootNf tPhasNf 1 (I 0) stepNf []]]
      -- Case C: StepFeeFault (AcceptedL2TxFeeFault: fee = baseBody.bsFee = 200_000, trace claims 0 -> 199_999)
      evKeyL2 = Constr 2 [B tfBase.tfTxId]
      stepL2Fee = mkStep 0 evKeyL2 2 emptyRoot emptyRoot 0 199_999
      tPhasL2 = mkSingleLeafPair (serialise (I 0)) (serialise stepL2Fee)
      tRootL2 = countedRoot 4 tPhasL2 1
      l2Phas = mkSingleLeafPair tfBase.tfTxId (serialise l2LeafValid)
      l2Root = countedRoot 2 l2Phas 1
      hdrL2 = mkHeader defaultHdrCfg {hcTxsRoot = l2Root, hcTraceRoot = tRootL2, hcL2Cnt = 1}
      faultL2 =
        Constr
          9
          [ Constr
              1
              [ mkRootMem 4 tRootL2 tPhasL2 1 (I 0) stepL2Fee []
              , mkRootMem 2 l2Root l2Phas 1 (B tfBase.tfTxId) l2LeafValid []
              ]
          ]
      -- Case D: StepFeeFault (AcceptedForcedTxFeeFault)
      stepFFee = mkStep 0 evKeyF 1 emptyRoot emptyRoot 0 199_999
      tPhasFF = mkSingleLeafPair (serialise (I 0)) (serialise stepFFee)
      tRootFF = countedRoot 4 tPhasFF 1
      fPhasV = mkSingleLeafPair (serialise txOrderIdAuth) (serialise forcedLeafValid)
      fRootV = countedRoot 1 fPhasV 1
      hdrFF = mkHeader defaultHdrCfg {hcForcedRoot = fRootV, hcTraceRoot = tRootFF, hcForcedCnt = 1}
      faultFF =
        Constr
          9
          [ Constr
              2
              [ mkRootMem 4 tRootFF tPhasFF 1 (I 0) stepFFee []
              , mkRootMem 1 fRootV fPhasV 1 txOrderIdAuth forcedLeafValid []
              ]
          ]
      -- Reject when AcceptedForcedTxFeeFault fee matches (baseBody.bsFee = 200_000)
      stepFFOk = mkStep 0 evKeyF 1 emptyRoot emptyRoot 0 baseBody.bFee
      tPhasFFOk = mkSingleLeafPair (serialise (I 0)) (serialise stepFFOk)
      tRootFFOk = countedRoot 4 tPhasFFOk 1
      hdrFFOk = mkHeader defaultHdrCfg {hcForcedRoot = fRootV, hcTraceRoot = tRootFFOk, hcForcedCnt = 1}
      faultFFOk =
        Constr
          9
          [ Constr
              2
              [ mkRootMem 4 tRootFFOk tPhasFFOk 1 (I 0) stepFFOk []
              , mkRootMem 1 fRootV fPhasV 1 txOrderIdAuth forcedLeafValid []
              ]
          ]
   in spendGroup
        ledger
        "fraud_proofs/transition_trace/forced_v1.main"
        directParamsOf
        (Constr 0 [B (blake224 (serialise hdrF)), hdrF, faultF])
        [ spendWith directParams "InvalidForcedTransactionNoOpTransition accepted" Accept txF directRed
        , spendWith directParams "StepFeeFault (NonFeeStepFeeDelta) accepted" Accept (directFinalizeTx hdrNf faultNf) directRed
        , spendWith directParams "StepFeeFault (AcceptedL2TxFeeFault) accepted" Accept (directFinalizeTx hdrL2 faultL2) directRed
        , spendWith directParams "StepFeeFault (AcceptedForcedTxFeeFault) accepted" Accept (directFinalizeTx hdrFF faultFF) directRed
        , spendWith directParams "rejects AcceptedForcedTxFeeFault when fee matches" Reject (directFinalizeTx hdrFFOk faultFFOk) directRed
        , spendWith directParams "D1: trailing field on Args" (ShapeOnly d1Note) txF directRedTrailing
        , spendWith directParams "D2: sibling thread refused" (AikenDefect d2Note) (addSibling (threadNameForHdr hdrF) txF) directRed
        ]

-- =============================================================================
-- 6. route_v1.main

routeTests :: Ledger -> TestTree
routeTests ledger =
  let hdr = mkHeader defaultHdrCfg
      name = threadNameForHdr hdr
      hHash = blake224 (serialise hdr)
      inlineProof0 = Constr 0 [B hHash, hdr, Constr 8 [Constr 0 []]] -- CountFault -> index 0
      inlineProof4 = Constr 0 [B hHash, hdr, Constr 4 [Constr 4 [I 0, I 0, I 0]]] -- L2 (index 4 -> refused inline)
      -- Carriage proof for L2 (witness tag 4 -> kind 0, index 4)
      carL2Bytes = serialise (Constr 0 [B hHash, hdr, Constr 4 [Constr 4 [I 0, I 0, I 0]]])
      carL2Hash = blake256 carL2Bytes
      -- Carriage proof for Deposit (witness tag 3 -> kind 1, index 5)
      carDepBytes = serialise (Constr 0 [B hHash, hdr, Constr 4 [Constr 3 [I 0, I 0, I 0, I 0]]])
      carDepHash = blake256 carDepBytes
      -- Carriage proof for OmittedDueL1Event (fault tag 5, witness tag 0 -> index 6)
      carL1Data = Constr 0 [B hHash, hdr, Constr 5 [Constr 0 [I 0]]]
      carL1Bytes = serialise carL1Data
      -- Definite-list compact CBOR encoding of the same L1Event proof (as emitted by compactPlutusDataCarriageCbor)
      carL1CompactBytes =
        "\xd8\x79\x83"
          <> "\x58\x1c"
          <> hHash
          <> serialise hdr
          <> "\xd8\x7e\x81\xd8\x79\x81\x00"
      mkRouteTx targetHash outState refs =
        emptyTx
          { inputs = [threadInAt ownHash name (stepDatum none)]
          , referenceInputs = refs
          , outputs = [threadOutAt targetHash name (stepDatum (some outState))]
          , signatories = [prover]
          }
      txInline0 = mkRouteTx (finalHashes !! 0) inlineProof0 []
      redInline0 tx = Constr 1 [Constr 0 [I (inputAt tx), I 0, some inlineProof0, List []]]
      redInline0Trail tx = Constr 1 [Constr 0 [I (inputAt tx), I 0, some inlineProof0, List [], I 77]]
      txCarL2 = mkRouteTx (finalHashes !! 4) (initialStateD 0 carL2Hash) [chunkRefIn chunkRef carL2Bytes]
      redCar tx = Constr 1 [Constr 0 [I (inputAt tx), I 0, none, List [I (refIdx tx chunkRef)]]]
      txCarDep = mkRouteTx (finalHashes !! 5) (initialStateD 1 carDepHash) [chunkRefIn chunkRef carDepBytes]
      txCarL1 = mkRouteTx (finalHashes !! 6) carL1Data [chunkRefIn chunkRef carL1Bytes]
      txCarL1Compact = mkRouteTx (finalHashes !! 6) carL1Data [chunkRefIn chunkRef carL1CompactBytes]
      -- Oversized (~8.8 KB, 3 x 4096 B chunks) withdrawal proofs via Arm 1 proof_carriage.open
      splitCarriage bs
        | BS.null bs = []
        | otherwise = let (c, r) = BS.splitAt 4096 bs in c : splitCarriage r
      mkChunkRefs base bs = [(r, chunkRefIn r ch) | (i, ch) <- zip [0 ..] (splitCarriage bs), let r = refAt base i]
      carWdValidData = Constr 0 [B hHash, hdr, Constr 4 [Constr 0 [List (replicate 250 (B (BS.replicate 32 0x42)))]]]
      carWdValidChunks = mkChunkRefs 0xc0 (serialise carWdValidData)
      carWdNoOpData = Constr 0 [B hHash, hdr, Constr 4 [Constr 1 [List (replicate 250 (B (BS.replicate 32 0x43)))]]]
      carWdNoOpChunks = mkChunkRefs 0xc1 (serialise carWdNoOpData)
      carWdBadTagData = Constr 0 [B hHash, hdr, Constr 4 [Constr 2 [I 0]]]
      carWdBadTagBytes = serialise carWdBadTagData
      redCarChunks chunkPairs tx = Constr 1 [Constr 0 [I (inputAt tx), I 0, none, List [I (refIdx tx r) | (r, _) <- chunkPairs]]]
      txCarWdValid = mkRouteTx (finalHashes !! 2) carWdValidData (snd <$> carWdValidChunks)
      txCarWdNoOp = mkRouteTx (finalHashes !! 2) carWdNoOpData (snd <$> carWdNoOpChunks)
      txCarWdBadTag = mkRouteTx (finalHashes !! 2) carWdBadTagData [chunkRefIn chunkRef carWdBadTagBytes]
      txInline4Bad = mkRouteTx (finalHashes !! 4) inlineProof4 []
      redInline4Bad tx = Constr 1 [Constr 0 [I (inputAt tx), I 0, some inlineProof4, List []]]
      -- Arm 1 (StructuredCarriage): routes ALL 8 finals with compact datums
      redStructRef tx = Constr 1 [Constr 1 [I (inputAt tx), I 0, sdcStruct (sdcRef (refIdx tx chunkRef))]]
      mkRouteStructTx targetHash outState proofD =
        mkRouteTx targetHash outState [dataRefIn chunkRef proofD]
      scStep = mkStep 0 (Constr 2 [B tfBase.tfTxId]) 2 emptyRoot (h32 0xaa) 0 0
      sc0Proof = Constr 0 [B hHash, hdr, Constr 8 [Constr 0 []]]
      sc1Proof = Constr 0 [B hHash, hdr, Constr 3 [Constr 0 []]]
      sc2Proof = Constr 0 [B hHash, hdr, Constr 4 [Constr 0 [I 0]]]
      sc3Proof = Constr 0 [B hHash, hdr, Constr 9 [Constr 0 []]]
      sc4L2Proof =
        Constr
          0
          [ B hHash
          , hdr
          , Constr
              4
              [ Constr
                  4
                  [ mkRootMem 4 emptyRoot emptyRoot 1 (I 0) scStep []
                  , I 0
                  , mkRootMem 2 emptyRoot emptyRoot 1 (B tfBase.tfTxId) (B "l2-src") []
                  ]
              ]
          ]
      sc4L2Commit = yieldStructCommitM hHash hdr 4 scStep (B tfBase.tfTxId) "l2-src" Nothing
      sc4ForProof =
        Constr
          0
          [ B hHash
          , hdr
          , Constr
              4
              [ Constr
                  5
                  [ mkRootMem 4 emptyRoot emptyRoot 1 (I 0) scStep []
                  , I 0
                  , mkRootMem 1 emptyRoot emptyRoot 1 (B "fk") (B "for-src") []
                  ]
              ]
          ]
      sc4ForCommit = yieldStructCommitM hHash hdr 5 scStep (B "fk") "for-src" Nothing
      sc5DepProof =
        Constr
          0
          [ B hHash
          , hdr
          , Constr
              4
              [ Constr
                  3
                  [ mkRootMem 4 emptyRoot emptyRoot 1 (I 0) scStep []
                  , I 0
                  , mkRootMem 3 emptyRoot emptyRoot 1 depIdAuth (B "dep-src") []
                  , Constr 0 [B "pk", B "proj-val", List []]
                  ]
              ]
          ]
      sc5DepCommit = yieldStructCommitM hHash hdr 3 scStep depIdAuth "dep-src" (Just (B "pk", "proj-val"))
      sc6DepProof = Constr 0 [B hHash, hdr, Constr 5 [Constr 0 [I 0]]]
      sc6ForProof = Constr 0 [B hHash, hdr, Constr 5 [Constr 2 [I 0]]]
      sc7Proof = Constr 0 [B hHash, hdr, Constr 6 [I 0, I 0]]
   in spendGroup
        ledger
        "fraud_proofs/transition_trace/route_v1.main"
        routeParamsOf
        inlineProof0
        [ spendWith routeParams "inline CountFault -> final[0]" Accept txInline0 redInline0
        , spendWith routeParams "inline L2TransactionTransition rejected (must use carriage)" Reject txInline4Bad redInline4Bad
        , spendWith routeParams "carriage L2TransactionTransition -> final[4] initial(0)" Accept txCarL2 redCar
        , spendWith routeParams "carriage ValidDepositTransition -> final[5] initial(1)" Accept txCarDep redCar
        , spendWith routeParams "carriage OmittedDueL1Event -> final[6] inline data" Accept txCarL1 redCar
        , spendWith routeParams "carriage OmittedDueL1Event compact definite CBOR -> final[6]" Accept txCarL1Compact redCar
        , spendWith routeParams "carriage oversized ValidWithdrawalTransition (~8.8 KB) -> final[2]" Accept txCarWdValid (redCarChunks carWdValidChunks)
        , spendWith routeParams "carriage oversized InvalidWithdrawalNoOpTransition (~8.8 KB) -> final[2]" Accept txCarWdNoOp (redCarChunks carWdNoOpChunks)
        , spendWith routeParams "carriage InvalidForcedTransactionNoOpTransition (wTag 2) rejected in Arm 1" Reject txCarWdBadTag redCar
        , spendWith routeParams "StructuredCarriage CountFault -> final[0] compact datum" Accept (mkRouteStructTx (finalHashes !! 0) (Constr 1 [B hHash]) sc0Proof) redStructRef
        , spendWith routeParams "StructuredCarriage SourceMembershipMismatch -> final[1] compact datum" Accept (mkRouteStructTx (finalHashes !! 1) (Constr 1 [B hHash]) sc1Proof) redStructRef
        , spendWith routeParams "StructuredCarriage ValidWithdrawalTransition -> final[2] compact datum" Accept (mkRouteStructTx (finalHashes !! 2) (Constr 1 [B hHash]) sc2Proof) redStructRef
        , spendWith routeParams "StructuredCarriage StepFeeFault -> final[3] compact datum" Accept (mkRouteStructTx (finalHashes !! 3) (Constr 1 [B hHash]) sc3Proof) redStructRef
        , spendWith routeParams "StructuredCarriage L2TransactionTransition -> final[4] structured yield(0)" Accept (mkRouteStructTx (finalHashes !! 4) (initialStateStructuredD 0 sc4L2Commit) sc4L2Proof) redStructRef
        , spendWith routeParams "StructuredCarriage ValidForcedTransactionTransition -> final[4] structured yield(2)" Accept (mkRouteStructTx (finalHashes !! 4) (initialStateStructuredD 2 sc4ForCommit) sc4ForProof) redStructRef
        , spendWith routeParams "StructuredCarriage ValidDepositTransition -> final[5] structured yield(1)" Accept (mkRouteStructTx (finalHashes !! 5) (initialStateStructuredD 1 sc5DepCommit) sc5DepProof) redStructRef
        , spendWith routeParams "StructuredCarriage OmittedDueDeposit -> final[6] compact datum (wTag=0)" Accept (mkRouteStructTx (finalHashes !! 6) (Constr 1 [B hHash, I 0]) sc6DepProof) redStructRef
        , spendWith routeParams "StructuredCarriage OmittedDueForcedTransaction -> final[6] compact datum (wTag=2)" Accept (mkRouteStructTx (finalHashes !! 6) (Constr 1 [B hHash, I 2]) sc6ForProof) redStructRef
        , spendWith routeParams "StructuredCarriage DuplicateTraceEvent -> final[7] compact datum" Accept (mkRouteStructTx (finalHashes !! 7) (Constr 1 [B hHash]) sc7Proof) redStructRef
        , spendWith routeParams "StructuredCarriage wrong destination rejected" Reject (mkRouteStructTx (finalHashes !! 3) (Constr 1 [B hHash]) sc2Proof) redStructRef
        , spendWith routeParams "StructuredCarriage tampered header hash in datum rejected" Reject (mkRouteStructTx (finalHashes !! 0) (Constr 1 [B (hash28 0xff)]) sc0Proof) redStructRef
        , spendWith routeParams "StructuredCarriage wrong yield structCommit rejected" Reject (mkRouteStructTx (finalHashes !! 4) (initialStateStructuredD 0 (h32 0xff)) sc4L2Proof) redStructRef
        , spendWith routeParams "StructuredCarriage wrong l1_event wTag in datum rejected" Reject (mkRouteStructTx (finalHashes !! 6) (Constr 1 [B hHash, I 1]) sc6DepProof) redStructRef
        , spendWith routeParams "D1: trailing field on Args" (ShapeOnly d1Note) txInline0 redInline0Trail
        , spendWith routeParams "D2: sibling thread refused" (AikenDefect d2Note) (addSibling name txInline0) redInline0
        ]

-- =============================================================================
-- 7. accepted_transaction_v1.main

accTxV1Tests :: Ledger -> TestTree
accTxV1Tests ledger =
  let evKeyL2 = Constr 2 [B tfBase.tfTxId]
      e2sVal = Constr 0 [I 0, Constr 2 []]
      e2sPhas = mkSingleLeafPair (serialise evKeyL2) (serialise e2sVal)
      e2sRoot = countedRoot 5 e2sPhas 1
      stepL2 = mkStep 0 evKeyL2 2 emptyRoot (h32 0xaa) 0 0
      tPhas = mkSingleLeafPair (serialise (I 0)) (serialise stepL2)
      tRoot = countedRoot 4 tPhas 1
      l2Phas = mkSingleLeafPair tfBase.tfTxId (serialise l2LeafValid)
      l2Root = countedRoot 2 l2Phas 1
      hdr = mkHeader defaultHdrCfg {hcTxsRoot = l2Root, hcTraceRoot = tRoot, hcE2sRoot = e2sRoot, hcL2Cnt = 1}
      name = threadNameForHdr hdr
      hHash = blake224 (serialise hdr)
      faultL2 =
        Constr
          4
          [ Constr
              4
              [ mkRootMem 4 tRoot tPhas 1 (I 0) stepL2 []
              , mkRootMem 5 e2sRoot e2sPhas 1 evKeyL2 e2sVal []
              , mkRootMem 2 l2Root l2Phas 1 (B tfBase.tfTxId) (B (serialise l2LeafValid)) []
              ]
          ]
      carBytes = serialise (Constr 0 [B hHash, hdr, faultL2])
      carHash = blake256 carBytes
      st6 = initialStateD 0 carHash
      st0 = updateStateD st6 [(1, I 0)]
      st5 = updateStateD st6 [(1, I 5)]
      -- Phase 6 -> 0 (checks one_step_binding)
      tx6 =
        emptyTx
          { inputs = [threadInAt ownHash name (stepDatum (some st6))]
          , referenceInputs = [chunkRefIn chunkRef carBytes]
          , outputs = [threadOutAt ownHash name (stepDatum (some st0))]
          , signatories = [prover]
          }
      red6 tx = Constr 1 [mkYieldArgsD (inputAt tx) 0 0 0 [] [refIdx tx chunkRef] [] 0 none none none]
      red6Trail tx =
        case red6 tx of
          Constr 1 [Constr 0 fs] -> Constr 1 [Constr 0 (fs <> [I 99])]
          _ -> error "red6"
      -- Phase 0 -> yield delegation (l2OpenRole)
      yHash = bytes 28 0xe1
      yCred = ScriptCredential (ScriptHash (toBuiltin yHash))
      tx0 =
        emptyTx
          { inputs = [threadInAt ownHash name (stepDatum (some st0))]
          , referenceInputs = [yieldRefIn l2OpenRole yHash]
          , outputs = [threadOutAt ownHash name (stepDatum (some (updateStateD st0 [(1, I 1)])))]
          , withdrawals = [(yCred, 0)]
          , redeemers = [(Rewarding yCred, I 0)]
          , signatories = [prover]
          }
      red0 tx = Constr 1 [mkYieldArgsD (inputAt tx) 0 0 0 [refIdx tx yieldRef] [] [] 0 none none none]
      -- Phase 5 -> finalize with l2ReplayRole
      tx5 =
        emptyTx
          { inputs = [threadInAt ownHash name (stepDatum (some st5))]
          , referenceInputs = [yieldRefIn l2ReplayRole yHash]
          , outputs = [proofOut name]
          , mint = [(ttRoles.threadPolicy, tn name, -1), (ttRoles.proofPolicy, tn name, 1)]
          , withdrawals = [(yCred, 0)]
          , redeemers =
              [ (Minting ttRoles.threadPolicy, Constr 1 [B name])
              , (Minting ttRoles.proofPolicy, Constr 0 [B name, I 0])
              , (Rewarding yCred, I 0)
              ]
          }
      red5 tx = Constr 1 [mkYieldArgsD (inputAt tx) (outIdx ttRoles.proofAddress tx) 0 (redeemerAt tx (Minting ttRoles.proofPolicy)) [refIdx tx yieldRef] [] [] 0 none none none]
      -- Reject wrong kind (kind = 1 deposit)
      txBadKind =
        emptyTx
          { inputs = [threadInAt ownHash name (stepDatum (some (initialStateD 1 carHash)))]
          , referenceInputs = [chunkRefIn chunkRef carBytes]
          , outputs = [threadOutAt ownHash name (stepDatum (some (updateStateD (initialStateD 1 carHash) [(1, I 0)])))]
          , signatories = [prover]
          }
   in spendGroup
        ledger
        "fraud_proofs/transition_trace/accepted_transaction_v1.main"
        accTxParamsOf
        st6
        [ spendWith accTxParams "phase 6 L2 binding -> phase 0" Accept tx6 red6
        , spendWith accTxParams "phase 0 delegates to l2_open yield" Accept tx0 red0
        , spendWith accTxParams "phase 5 finalizes with l2_replay yield" Accept tx5 red5
        , spendWith accTxParams "rejects deposit kind (kind=1)" Reject txBadKind red6
        , spendWith accTxParams "D1: trailing field on Args" (ShapeOnly d1Note) tx6 red6Trail
        , spendWith accTxParams "D2: sibling thread refused" (AikenDefect d2Note) (addSibling name tx6) red6
        ]

-- =============================================================================
-- 8. deposit_v1.main

depositV1Tests :: Ledger -> TestTree
depositV1Tests ledger =
  let evKeyD = Constr 3 [depIdAuth]
      e2sVal = Constr 0 [I 0, Constr 3 []]
      e2sPhas = mkSingleLeafPair (serialise evKeyD) (serialise e2sVal)
      e2sRoot = countedRoot 5 e2sPhas 1
      stepD = mkStep 0 evKeyD 3 emptyRoot (h32 0xaa) 0 0
      tPhas = mkSingleLeafPair (serialise (I 0)) (serialise stepD)
      tRoot = countedRoot 4 tPhas 1
      depInfoBytes = serialise depInfoAuth
      dPhas = mkSingleLeafPair (serialise depIdAuth) depInfoBytes
      dRoot = countedRoot 3 dPhas 1
      hdr = mkHeader defaultHdrCfg {hcDepRoot = dRoot, hcTraceRoot = tRoot, hcE2sRoot = e2sRoot, hcDepCnt = 1}
      name = threadNameForHdr hdr
      hHash = blake224 (serialise hdr)
      projWit = Constr 0 [B (outrefKey (h32 0x7a) 3), B baseOutDesc, List []]
      faultD =
        Constr
          4
          [ Constr
              3
              [ mkRootMem 4 tRoot tPhas 1 (I 0) stepD []
              , mkRootMem 5 e2sRoot e2sPhas 1 evKeyD e2sVal []
              , mkRootMem 3 dRoot dPhas 1 depIdAuth (B depInfoBytes) []
              , projWit
              ]
          ]
      carBytes = serialise (Constr 0 [B hHash, hdr, faultD])
      carHash = blake256 carBytes
      st6 = initialStateD 1 carHash
      st0 = updateStateD st6 [(1, I 0)]
      st5 = updateStateD st6 [(1, I 5)]
      yHash = bytes 28 0xe2
      yCred = ScriptCredential (ScriptHash (toBuiltin yHash))
      tx6 =
        emptyTx
          { inputs = [threadInAt ownHash name (stepDatum (some st6))]
          , referenceInputs = [chunkRefIn chunkRef carBytes]
          , outputs = [threadOutAt ownHash name (stepDatum (some st0))]
          , signatories = [prover]
          }
      red6 tx = Constr 1 [mkYieldArgsD (inputAt tx) 0 0 0 [] [refIdx tx chunkRef] [] 0 none none none]
      red6Trail tx =
        case red6 tx of
          Constr 1 [Constr 0 fs] -> Constr 1 [Constr 0 (fs <> [I 99])]
          _ -> error "red6"
      tx0 =
        emptyTx
          { inputs = [threadInAt ownHash name (stepDatum (some st0))]
          , referenceInputs = [yieldRefIn depositProjectionRole yHash]
          , outputs = [threadOutAt ownHash name (stepDatum (some (updateStateD st0 [(1, I 2)])))]
          , withdrawals = [(yCred, 0)]
          , redeemers = [(Rewarding yCred, I 0)]
          , signatories = [prover]
          }
      red0 tx = Constr 1 [mkYieldArgsD (inputAt tx) 0 0 0 [refIdx tx yieldRef] [] [] 0 none none none]
      -- Phase 5 finalize + require_completed_fraud_witness (PreviouslyRecorded at sqRef)
      sqIn = TxInInfo sqRef (sqNodeOut sqHash hdr catchUpBlockTime (some (B name)))
      tx5 =
        emptyTx
          { inputs = [threadInAt ownHash name (stepDatum (some st5))]
          , referenceInputs = [yieldRefIn depositReplayRole yHash, hubRefIn, sqIn]
          , outputs = [proofOut name]
          , validRange = closedRange (catchUpBlockTime + 100) (catchUpBlockTime + 500)
          , mint = [(ttRoles.threadPolicy, tn name, -1), (ttRoles.proofPolicy, tn name, 1)]
          , withdrawals = [(yCred, 0)]
          , redeemers =
              [ (Minting ttRoles.threadPolicy, Constr 1 [B name])
              , (Minting ttRoles.proofPolicy, Constr 0 [B name, I 0])
              , (Rewarding yCred, I 0)
              ]
          }
      red5 tx =
        Constr
          1
          [ mkYieldArgsD
              (inputAt tx)
              (outIdx ttRoles.proofAddress tx)
              (refIdx tx hubRef)
              (redeemerAt tx (Minting ttRoles.proofPolicy))
              [refIdx tx yieldRef]
              []
              []
              0
              none
              none
              (some (Constr 1 [I (refIdx tx sqRef)]))
          ]
      txBadKind =
        emptyTx
          { inputs = [threadInAt ownHash name (stepDatum (some (initialStateD 0 carHash)))]
          , referenceInputs = [chunkRefIn chunkRef carBytes]
          , outputs = [threadOutAt ownHash name (stepDatum (some (updateStateD (initialStateD 0 carHash) [(1, I 0)])))]
          , signatories = [prover]
          }
   in spendGroup
        ledger
        "fraud_proofs/transition_trace/deposit_v1.main"
        depV1ParamsOf
        st6
        [ spendWith depV1Params "phase 6 deposit binding -> phase 0" Accept tx6 red6
        , spendWith depV1Params "phase 0 delegates to deposit_projection yield" Accept tx0 red0
        , spendWith depV1Params "phase 5 finalizes with deposit_replay + completed fraud witness" Accept tx5 red5
        , spendWith depV1Params "rejects L2 kind (kind=0)" Reject txBadKind red6
        , spendWith depV1Params "D1: trailing field on Args" (ShapeOnly d1Note) tx6 red6Trail
        , spendWith depV1Params "D2: sibling thread refused" (AikenDefect d2Note) (addSibling name tx6) red6
        ]

-- =============================================================================
-- 9. l1_event_v1.main

l1EventV1Tests :: Ledger -> TestTree
l1EventV1Tests ledger =
  let hdr = mkHeader defaultHdrCfg
      name = threadNameForHdr hdr
      hHash = blake224 (serialise hdr)
      proofDep = Constr 0 [B hHash, hdr, Constr 5 [Constr 0 [mkRootNonMem 3 emptyRoot emptyRoot 0 depIdAuth []]]]
      proofForced = Constr 0 [B hHash, hdr, Constr 5 [Constr 2 [I 0, B txOrderAssetName, Constr 0 [], mkRootNonMem 1 emptyRoot emptyRoot 0 txOrderIdAuth []]]]
      yHash = bytes 28 0xe3
      yCred = ScriptCredential (ScriptHash (toBuiltin yHash))
      sqIn = TxInInfo sqRef (sqNodeOut sqHash hdr catchUpBlockTime (some (B name)))
      mkL1Tx prf role =
        emptyTx
          { inputs = [threadInAt ownHash name (stepDatum (some prf))]
          , referenceInputs = [hubRefIn, sqIn, yieldRefIn role yHash]
          , outputs = [proofOut name]
          , validRange = closedRange (catchUpBlockTime + 100) (catchUpBlockTime + 500)
          , mint = [(ttRoles.threadPolicy, tn name, -1), (ttRoles.proofPolicy, tn name, 1)]
          , withdrawals = [(yCred, 0)]
          , redeemers =
              [ (Minting ttRoles.threadPolicy, Constr 1 [B name])
              , (Minting ttRoles.proofPolicy, Constr 0 [B name, I 0])
              , (Rewarding yCred, I 0)
              ]
          }
      txDep = mkL1Tx proofDep l1EventYieldRole
      txForced = mkL1Tx proofForced forcedEventYieldRole
      txWrongRole = mkL1Tx proofDep forcedEventYieldRole
      redL1 tx =
        Constr
          1
          [ mkL1EventArgsD
              (inputAt tx)
              (outIdx ttRoles.proofAddress tx)
              (refIdx tx hubRef)
              (redeemerAt tx (Minting ttRoles.proofPolicy))
              0
              none
              (Constr 1 [I (refIdx tx sqRef)])
              (refIdx tx yieldRef)
          ]
      redL1Trail tx =
        case redL1 tx of
          Constr 1 [Constr 0 fs] -> Constr 1 [Constr 0 (fs <> [I 99])]
          _ -> error "redL1"
   in spendGroup
        ledger
        "fraud_proofs/transition_trace/l1_event_v1.main"
        depV1ParamsOf
        proofDep
        [ spendWith l1EvV1Params "OmittedDueDeposit dispatches to l1EventYieldRole" Accept txDep redL1
        , spendWith l1EvV1Params "OmittedDueForcedTransaction dispatches to forcedEventYieldRole" Accept txForced redL1
        , spendWith l1EvV1Params "rejects mismatched yield role" Reject txWrongRole redL1
        , spendWith l1EvV1Params "D1: trailing field on Args" (ShapeOnly d1Note) txDep redL1Trail
        , spendWith l1EvV1Params "D2: sibling thread refused" (AikenDefect d2Note) (addSibling name txDep) redL1
        ]

-- =============================================================================
-- 10 & 11. l1_event_yield.{timing, forced_timing}

l1EventYieldTests :: Ledger -> [TestTree]
l1EventYieldTests ledger =
  let -- Timing: OmittedDueDeposit (eligible inclusion_time = 1500, absent in empty deposits_root)
      hdrEmpty = mkHeader defaultHdrCfg
      hHashEmpty = blake224 (serialise hdrEmpty)
      depPayload = Constr 0 [Constr 0 [depIdAuth, depInfoAuth]]
      (depOrderIn, _) = mkOrderRefIn depPolicy depAddr depPayload 1500
      (depOrderInLate, _) = mkOrderRefIn depPolicy depAddr depPayload 2500
      prfOmitDep = Constr 0 [B hHashEmpty, hdrEmpty, Constr 5 [Constr 0 [mkRootNonMem 3 emptyRoot emptyRoot 0 depIdAuth []]]]
      feeWalletIn = TxInInfo (refAt 0xfe 0) (TxOut (Address (PubKeyCredential prover) Nothing) (value 5_000_000 []) NoOutputDatum Nothing)
      feeWalletIn2 = TxInInfo (refAt 0xfe 1) (TxOut (Address (PubKeyCredential prover) Nothing) (value 5_000_000 []) NoOutputDatum Nothing)
      mkTimingTx hdr prf orderIn =
        let nm = threadNameForHdr hdr
            tx =
              emptyTx
                { inputs = [feeWalletIn, threadInAt dispatcherHash nm (stepDatum (some prf)), feeWalletIn2]
                , referenceInputs = [hubRefIn, orderIn]
                , validRange = closedRange (hdrEnd + 100) (hdrEnd + 500)
                }
            red = Constr 1 [mkL1EventArgsD 1 0 (refIdx tx hubRef) 0 (refIdx tx histRef) none (I 0) 0]
         in tx {redeemers = [(Spending ownRef, red)]}
      -- OutOfWindowDeposit (inclusion_time = 2500 > hdrEnd, present in deposits_root)
      depInfoBytes = serialise depInfoAuth
      dPhas = mkSingleLeafPair (serialise depIdAuth) depInfoBytes
      dRoot = countedRoot 3 dPhas 1
      hdrDep = mkHeader defaultHdrCfg {hcDepRoot = dRoot, hcDepCnt = 1}
      prfOowDep = Constr 0 [B (blake224 (serialise hdrDep)), hdrDep, Constr 7 [Constr 0 [mkRootMem 3 dRoot dPhas 1 depIdAuth (B depInfoBytes) []]]]
      -- Forced timing: OmittedDueForcedTransaction (inclusion_time = 1500 in (1000, 2000])
      omittedWith key = Constr 0 [B hHashEmpty, hdrEmpty, Constr 5 [Constr 2 [I 0, B txOrderAssetName, Constr 0 [], mkRootNonMem 1 emptyRoot emptyRoot 0 key []]]]
      prfOmitForced = omittedWith txOrderIdAuth
      malformedKey tag extra = case txOrderIdAuth of
        Constr _ fields -> omittedWith (Constr tag (fields <> extra))
        _ -> error "expected an output reference"
      mkForcedTx hdr prf ordIn =
        let nm = threadNameForHdr hdr
            tx =
              emptyTx
                { inputs = [threadInAt dispatcherHash nm (stepDatum (some prf))]
                , referenceInputs = [hubRefIn, ordIn]
                }
            red = Constr 1 [mkL1EventArgsD 0 0 (refIdx tx hubRef) 0 (refIdx tx txOrderRef) none (I 0) 0]
         in tx {redeemers = [(Spending ownRef, red)]}
      -- OutOfWindowForcedTransaction (inclusion_time = 2500 > hdrEnd, present in forced_transactions_root)
      fPhas = mkSingleLeafPair (serialise txOrderIdAuth) (serialise forcedLeafValid)
      fRoot = countedRoot 1 fPhas 1
      hdrFor = mkHeader defaultHdrCfg {hcForcedRoot = fRoot, hcForcedCnt = 1}
      prfOowForced = Constr 0 [B (blake224 (serialise hdrFor)), hdrFor, Constr 7 [Constr 2 [I 0, B txOrderAssetName, Constr 0 [], mkRootMem 1 fRoot fPhas 1 txOrderIdAuth forcedLeafValid []]]]
   in [ yieldGroup
          ledger
          "fraud_proofs/transition_trace/l1_event_yield.timing"
          timingParams
          [ withdrawCase timingParams "OmittedDueDeposit accepted" Accept (mkTimingTx hdrEmpty prfOmitDep depOrderIn) (I 0)
          , withdrawCase timingParams "OmittedDueDeposit ineligible time rejected" Reject (mkTimingTx hdrEmpty prfOmitDep depOrderInLate) (I 0)
          , withdrawCase timingParams "OutOfWindowDeposit accepted" Accept (mkTimingTx hdrDep prfOowDep depOrderInLate) (I 0)
          , withdrawCase timingParams "OutOfWindowDeposit eligible time rejected" Reject (mkTimingTx hdrDep prfOowDep depOrderIn) (I 0)
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/l1_event_yield.forced_timing"
          forcedTimingParams
          [ withdrawCase forcedTimingParams "OmittedDueForcedTransaction accepted" Accept (mkForcedTx hdrEmpty prfOmitForced (txOrderRefIn 1500)) (I 0)
          , withdrawCase forcedTimingParams "OmittedDueForcedTransaction rejects a different key constructor" Reject (mkForcedTx hdrEmpty (malformedKey 1 []) (txOrderRefIn 1500)) (I 0)
          , withdrawCase forcedTimingParams "OmittedDueForcedTransaction rejects a trailing key field" Reject (mkForcedTx hdrEmpty (malformedKey 0 [I 1]) (txOrderRefIn 1500)) (I 0)
          , withdrawCase forcedTimingParams "OmittedDueForcedTransaction out-of-window rejected" Reject (mkForcedTx hdrEmpty prfOmitForced (txOrderRefIn 2500)) (I 0)
          , withdrawCase forcedTimingParams "OutOfWindowForcedTransaction accepted" Accept (mkForcedTx hdrFor prfOowForced (txOrderRefIn 2500)) (I 0)
          , withdrawCase forcedTimingParams "OutOfWindowForcedTransaction in-window rejected" Reject (mkForcedTx hdrFor prfOowForced (txOrderRefIn 1500)) (I 0)
          ]
      ]

-- =============================================================================
-- 12..19. Output pipeline & deposit yields

bytesSum :: ByteString -> SumM
bytesSum bs =
  let n = toInteger (BS.length bs)
      cl = (if n < 24 then 1 else 2) + n
      m = 4 + if n == 0 then 1 else (n - 1) `div` 8 + 1
      chunkR = blake256 ("MidgardCekBlobChunkV1" <> cborBytes bs)
      r = blake256 ("MidgardCekDataNodeV1\x85\x05\x58\x20" <> chunkR <> cborUint n <> cborUint cl <> cborUint m)
   in SumM r cl m

uintSum :: Integer -> SumM
uintSum n =
  let cbor = cborUint n
      cl = toInteger (BS.length cbor)
      r = blake256 ("MidgardCekDataNodeV1\x84\x04\x58\x20" <> blake256 ("MidgardCekBlobChunkV1" <> cborBytes cbor) <> cborUint cl <> cborUint 5)
   in SumM r cl 5

prependPair :: SumM -> SumM -> SeqM -> SeqM
prependPair (SumM kr kcl km) (SumM vr vcl vm) (SeqM tr tc tcl tm) =
  let c = tc + 1
      cl = kcl + vcl + tcl
      m = km + vm + tm
      r =
        blake256
          ( "MidgardCekDataPairNodeV1\x8a\x58\x20"
              <> kr
              <> cborUint kcl
              <> cborUint km
              <> "\x58\x20"
              <> vr
              <> cborUint vcl
              <> cborUint vm
              <> "\x58\x20"
              <> tr
              <> cborUint c
              <> cborUint cl
              <> cborUint m
          )
   in SeqM r c cl m

constrSum :: Integer -> [SumM] -> SumM
constrSum tag fields =
  let SeqM lr lc lcl lm = foldr prependList emptyListSeqM fields
      prependList (SumM fr fcl fm) (SeqM tr tc tcl tm) =
        let c = tc + 1
            cl = fcl + tcl
            m = fm + tm
            r =
              blake256
                ( "MidgardCekDataListNodeV1\x87\x58\x20"
                    <> fr
                    <> cborUint fcl
                    <> cborUint fm
                    <> "\x58\x20"
                    <> tr
                    <> cborUint c
                    <> cborUint cl
                    <> cborUint m
                )
         in SeqM r c cl m
      tagBytes = if tag <= 6 then 2 else 3
      listOverhead = if lc == 0 then 1 else 2
      totalCl = tagBytes + listOverhead + lcl
      totalM = 4 + lm
      r = blake256 ("MidgardCekDataNodeV1\x86\x00" <> cborUint tag <> cborUint lc <> "\x58\x20" <> lr <> cborUint totalCl <> cborUint totalM)
   in SumM r totalCl totalM

encodeAdaOnlyDesc :: Integer -> ByteString -> (SumM, SumM, SumM) -> ByteString
encodeAdaOnlyDesc idx rawOut (s1, s2, s3) =
  let encSum (SumM r cl m) = "\x83\x58\x20" <> r <> cborUint cl <> cborUint m
      emptyFront = blake256 "MidgardValidationMerkleFrontierV1\x00\x80"
      (ic, _, _) = boundedItemCommitmentM 2 idx rawOut
   in "\x90\x01"
        <> cborUint idx
        <> cborUint (toInteger (BS.length rawOut))
        <> "\x58\x20"
        <> ic
        <> cborBytes ("\x60" <> bytes 28 0x1c)
        <> cborUint 2_000_000
        <> "\x00"
        <> "\x58\x20"
        <> emptyFront
        <> "\x05"
        <> "\x20"
        <> "\x40\x00\x40"
        <> encSum s1
        <> encSum s2
        <> encSum s3

bridgedL2Pol :: ByteString -> ByteString
bridgedL2Pol l1Pol = blake224 ("\xffMidgardBridgedL1PolicyV1" <> l1Pol)

ada2MValSumM :: SumM
ada2MValSumM =
  mapSumM (prependPair (bytesSum "") (mapSumM (prependPair (bytesSum "") (uintSum 2_000_000) emptyPairSeqM)) emptyPairSeqM)

baseOutDescAt3 :: ByteString
baseOutDescAt3 =
  let payCred = constrSum 0 [bytesSum (bytes 28 0x1c)]
      noneSum = constrSum 1 []
      addrSum = constrSum 0 [payCred, noneSum]
      txOutSum = constrSum 0 [addrSum, ada2MValSumM, constrSum 0 [], noneSum]
   in encodeAdaOnlyDesc 3 baseOutCbor (txOutSum, txOutSum, noneSum)

mkDispYieldTx :: Data -> Data -> [TxInInfo] -> [Integer] -> [Integer] -> Data -> Tx
mkDispYieldTx curState nextState refs pIdxs oIdxs depOpenOpt =
  let nm = bytes 32 0xaa
      feeInBefore = TxInInfo (refAt 0xfd 0) (TxOut (Address (PubKeyCredential prover) Nothing) (value 5_000_000 []) NoOutputDatum Nothing)
      feeInAfter = TxInInfo (refAt 0xfd 1) (TxOut (Address (PubKeyCredential prover) Nothing) (value 5_000_000 []) NoOutputDatum Nothing)
      tx =
        emptyTx
          { inputs = [feeInBefore, threadInAt dispatcherHash nm (stepDatum (some curState)), feeInAfter]
          , referenceInputs = refs
          , outputs = [threadOutAt dispatcherHash nm (stepDatum (some nextState))]
          }
      args = mkYieldArgsD 1 0 0 0 [] pIdxs oIdxs 0 none depOpenOpt none
   in tx {redeemers = [(Spending ownRef, Constr 1 [args])]}

outputPipelineYieldTests :: Ledger -> [TestTree]
outputPipelineYieldTests ledger =
  let -- 12. output_step.descriptor
      descClaimOk = Constr 0 [I 0, B baseOutCbor, B baseOutDesc, baseOutFacts, baseOutSummaries]
      descClaimBad = Constr 0 [I 0, B baseOutCbor, B (h32 0xff), baseOutFacts, baseOutSummaries]
      -- Inline-datum (I 42 = 0x18 0x2a) output fixture for output_step / output_scan / output_summaries / deposit_summaries
      unprot = "\x60" <> bytes 28 0x1c
      datOutCbor = "\xa3\x00\x58\x1d" <> unprot <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0\x02\x42\x18\x2a"
      datOutHash = blake256 datOutCbor
      datOutScanMidCbor =
        encodeRawItemM . snd $
          mkScanCtrl 4 45 3 1 unprot 2_000_000 5 0 0 0 "" "" "" 0 [] 43 2 0 (-1) (-1) (-1) 0
      (datOutFacts, datOutScanDoneW) =
        mkScanCtrl 7 45 3 1 unprot 2_000_000 5 0 0 0 "" "" "" 0 [] 43 2 0 (-1) (-1) (-1) 0
      datOutScanDoneCbor = encodeRawItemM datOutScanDoneW
      datOutSummariesM =
        let payCred = constrSum 0 [bytesSum (bytes 28 0x1c)]
            noneSum = constrSum 1 []
            addrSum = constrSum 0 [payCred, noneSum]
            d42 = uintSum 42
            txOutSum = constrSum 0 [addrSum, ada2MValSumM, constrSum 2 [d42], noneSum]
         in (txOutSum, txOutSum, constrSum 0 [d42])
      datOutSummaries =
        let (s1, s2, s3) = datOutSummariesM
         in List [sumD s1, sumD s2, sumD s3]
      datOutDesc = encodeAdaOnlyDesc 0 datOutCbor datOutSummariesM
      datWalk1 = Constr 0 [List [], B "", I 1]
      datWalk0 = Constr 0 [List [], B "", I 0]
      datWalkBadBase = Constr 0 [List [], B (h32 0xff), I 1]
      descClaimDatOk = Constr 0 [I 0, B datOutCbor, B datOutDesc, datOutFacts, datOutSummaries]
      descClaimDatBad = Constr 0 [I 0, B datOutCbor, B baseOutDesc, datOutFacts, datOutSummaries]
      -- 13. output_step.summary
      sumClaimOk = Constr 0 [B baseOutCbor, baseOutFacts, baseOutSummaries, List baseOutValWitnesses, Constr 0 [List [], B "", I 0]]
      sumClaimBad = Constr 0 [B baseOutCbor, baseOutFacts, List [I 0, I 0, I 0], List baseOutValWitnesses, Constr 0 [List [], B "", I 0]]
      sumClaimDatOk = Constr 0 [B datOutCbor, datOutFacts, datOutSummaries, List baseOutValWitnesses, datWalk1]
      sumClaimDatPaused = Constr 0 [B datOutCbor, datOutFacts, datOutSummaries, List baseOutValWitnesses, datWalk0]
      sumClaimDatBadBase = Constr 0 [B datOutCbor, datOutFacts, datOutSummaries, List baseOutValWitnesses, datWalkBadBase]
      -- 14. output_scan.scan_output (4 stages completes 0->1->4->7 in one tx for Ada-only output; inline datum needs 2 txs)
      outHash = blake256 baseOutCbor
      stScan0 = updateStateD (initialStateD 0 (h32 0x11)) [(1, I 2), (7, B outHash)]
      stScanDone =
        updateStateD
          stScan0
          [ (1, I 7)
          , (11, B baseOutScanCtrlCbor)
          , (13, I baseOutValStart)
          , (14, I baseOutValEnd)
          ]
      txScan = mkDispYieldTx stScan0 stScanDone [chunkRefIn outChunkRef baseOutCbor] [] [0] none
      txScanBad = mkDispYieldTx (updateStateD stScan0 [(1, I 3)]) stScanDone [chunkRefIn outChunkRef baseOutCbor] [] [0] none
      stDatScan0 = updateStateD (initialStateD 0 (h32 0x11)) [(1, I 2), (7, B datOutHash)]
      stDatScanMid = updateStateD stDatScan0 [(1, I 2), (11, B datOutScanMidCbor), (13, I 33), (14, I 41)]
      stDatScanDone = updateStateD stDatScanMid [(1, I 7), (11, B datOutScanDoneCbor)]
      txScanDatMid = mkDispYieldTx stDatScan0 stDatScanMid [chunkRefIn outChunkRef datOutCbor] [] [0] none
      txScanDatResume = mkDispYieldTx stDatScanMid stDatScanDone [chunkRefIn outChunkRef datOutCbor] [] [0] none
      -- 15. output_value.value_output (phase 7 -> 8 with 1 NoWitness for 0 assets)
      stValDone =
        updateStateD
          stScanDone
          [ (1, I 8)
          , (12, B baseOutValCtrlCbor)
          , (15, some baseOutValSum)
          ]
      txVal = mkDispYieldTx stScanDone stValDone [] [] [] none
      txValEmpty = mkDispYieldTx stScanDone stValDone [] [] [] none
      -- 16. output_summaries.summaries (phase 8 -> 3, datumless and inline-datum)
      stSumsDone =
        updateStateD
          stValDone
          [ (1, I 3)
          , (10, Constr 0 [List [baseOutSummaries]])
          , (20, none)
          ]
      txSums = mkDispYieldTx stValDone stSumsDone [chunkRefIn outChunkRef baseOutCbor] [] [0] none
      txSumsBad = mkDispYieldTx (updateStateD stValDone [(1, I 7)]) stSumsDone [chunkRefIn outChunkRef baseOutCbor] [] [0] none
      stDatValDone =
        updateStateD
          stDatScanDone
          [ (1, I 8)
          , (12, B baseOutValCtrlCbor)
          , (15, some baseOutValSum)
          ]
      stDatWalkMid = updateStateD stDatValDone [(20, some (Constr 0 [I 43, Constr 0 [], B ""]))]
      stDatSumsDone =
        updateStateD
          stDatValDone
          [ (1, I 3)
          , (10, Constr 0 [List [datOutSummaries]])
          , (20, none)
          ]
      txSumsDat = mkDispYieldTx stDatValDone stDatSumsDone [chunkRefIn outChunkRef datOutCbor] [] [0] none
      txSumsDatPause = mkDispYieldTx stDatValDone stDatWalkMid [chunkRefIn outChunkRef datOutCbor] [] [0] none
      txSumsDatResume = mkDispYieldTx stDatWalkMid stDatSumsDone [chunkRefIn outChunkRef datOutCbor] [] [0] none
      badDatOutCbor = "\xa3\x00\x58\x1d" <> unprot <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0\x02\x42\x18\x05"
      stBadDatVal = updateStateD stDatValDone [(7, B (blake256 badDatOutCbor))]
      stBadDatSums = updateStateD stDatSumsDone [(7, B (blake256 badDatOutCbor))]
      txSumsDatNonCanon = mkDispYieldTx stBadDatVal stBadDatSums [chunkRefIn outChunkRef badDatOutCbor] [] [0] none
      -- 17. output_assembly.assembly (phase 3 -> 4 for kind=0, phase 3 -> 9 using deposit_index for kind=1)
      stAsmDone =
        updateStateD
          stSumsDone
          [ (1, I 4)
          , (16, B baseOutDesc)
          ]
      txAsm = mkDispYieldTx stSumsDone stAsmDone [chunkRefIn outChunkRef baseOutCbor] [] [0] none
      txAsmBad = mkDispYieldTx (updateStateD stSumsDone [(1, I 8)]) stAsmDone [chunkRefIn outChunkRef baseOutCbor] [] [0] none
      stAsmDepIn = updateStateD stSumsDone [(0, I 1), (17, I 3)]
      stAsmDepDone = updateStateD stAsmDepIn [(1, I 9), (16, B baseOutDescAt3)]
      txAsmDep = mkDispYieldTx stAsmDepIn stAsmDepDone [chunkRefIn outChunkRef baseOutCbor] [] [0] none
      txAsmDepWrongPhase = mkDispYieldTx stAsmDepIn (updateStateD stAsmDepDone [(1, I 4)]) [chunkRefIn outChunkRef baseOutCbor] [] [0] none
      txAsmDepWrongIdx = mkDispYieldTx stAsmDepIn (updateStateD stAsmDepDone [(16, B baseOutDesc)]) [chunkRefIn outChunkRef baseOutCbor] [] [0] none
      -- 18. deposit_summaries.summaries (kind=1, phase 8 -> 3, datumless and inline-datum)
      stDepVal = updateStateD stValDone [(0, I 1)]
      stDepSums = updateStateD stSumsDone [(0, I 1)]
      txDepSums = mkDispYieldTx stDepVal stDepSums [chunkRefIn outChunkRef baseOutCbor] [] [0] none
      txDepSumsBadKind = mkDispYieldTx stValDone stSumsDone [chunkRefIn outChunkRef baseOutCbor] [] [0] none
      stDepDatVal = updateStateD stDatValDone [(0, I 1)]
      stDepDatSums = updateStateD stDatSumsDone [(0, I 1)]
      txDepSumsDat = mkDispYieldTx stDepDatVal stDepDatSums [chunkRefIn outChunkRef datOutCbor] [] [0] none
      -- 19. deposit_value.value_output (kind=1, phase 7 -> 10, Ada-only and multi-asset bridged deposits)
      depPayload = Constr 0 [Constr 0 [depIdAuth, depInfoAuth]]
      (depOrderIn, depComm) = mkOrderRefIn depPolicy depAddr depPayload 1500
      depOpenD = Constr 0 [depPayload, origAssetsData]
      stDepScan =
        updateStateD
          stScanDone
          [ (0, I 1)
          , (18, B (serialise depComm))
          , (19, I 0)
          ]
      stDepValDone =
        updateStateD
          stDepScan
          [ (1, I 10)
          , (12, B baseOutValCtrlCbor)
          , (15, some baseOutValSum)
          ]
      txDepVal = mkDispYieldTx stDepScan stDepValDone [] [] [] (some depOpenD)
      -- 2-asset bridged deposit fixture (L1 policy 0xa1 -> bridged L2 policy, tokens "aa":10 and "zz":15)
      l1Pol1 = bytes 28 0xa1
      l2Pol1 = bridgedL2Pol l1Pol1
      leafAA = assetLeafHashM l2Pol1 "aa" 10
      leafZZ = assetLeafHashM l2Pol1 "zz" 15
      multiPeaks = peaksOfM [leafAA, leafZZ]
      multiScanCtrlCbor =
        encodeRawItemM . snd $
          mkScanCtrl 7 80 2 0 unprot 2_000_000 46 0 0 0 l2Pol1 "" "" 2 multiPeaks (-1) 0 0 (-1) (-1) (-1) 0
      origAssetsMulti =
        Map
          [ (B "", Map [(B "", I 2_000_000)])
          , (B l1Pol1, Map [(B "aa", I 10), (B "zz", I 15)])
          ]
      commMulti =
        Constr
          0
          [ B depPolicy
          , Constr 0 []
          , depIdAuth
          , I 1500
          , B (blake256 (serialise depPayload))
          , B (blake256 (serialise origAssetsMulti))
          ]
      depOpenMulti = Constr 0 [depPayload, origAssetsMulti]
      stDepScanMulti =
        updateStateD
          stDepScan
          [ (11, B multiScanCtrlCbor)
          , (18, B (serialise commMulti))
          , (19, I 2)
          ]
      witZZ = Constr 1 [B l2Pol1, B "zz", I 15, List [B leafAA]]
      witAA = Constr 1 [B l2Pol1, B "aa", I 10, List [B leafZZ]]
      curAssets1 = prependPair (bytesSum "zz") (uintSum 15) emptyPairSeqM
      multiValCtrl1Cbor = encodeRawItemM . snd $ mkValueCtrl 0 1 l2Pol1 curAssets1 emptyPairSeqM Nothing
      stDepValMultiMid =
        updateStateD
          stDepScanMulti
          [ (1, I 7)
          , (12, B multiValCtrl1Cbor)
          , (15, none)
          ]
      pol1ToksSum = mapSumM (prependPair (bytesSum "aa") (uintSum 10) curAssets1)
      pol1Entries = prependPair (bytesSum l2Pol1) pol1ToksSum emptyPairSeqM
      adaToksSum = mapSumM (prependPair (bytesSum "") (uintSum 2_000_000) emptyPairSeqM)
      multiValSumM = mapSumM (prependPair (bytesSum "") adaToksSum pol1Entries)
      multiValCtrlDoneCbor = encodeRawItemM . snd $ mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just multiValSumM)
      stDepValMultiDone =
        updateStateD
          stDepScanMulti
          [ (1, I 10)
          , (12, B multiValCtrlDoneCbor)
          , (15, some (sumD multiValSumM))
          ]
      txDepValMultiFull = mkDispYieldTx stDepScanMulti stDepValMultiDone [] [] [] (some depOpenMulti)
      txDepValMultiPart1 = mkDispYieldTx stDepScanMulti stDepValMultiMid [] [] [] (some depOpenMulti)
      txDepValMultiPart2 = mkDispYieldTx stDepValMultiMid stDepValMultiDone [] [] [] (some depOpenMulti)
      multiRedFull = List [List [witZZ, I 1], List [witAA, I 0], List [Constr 0 [], I (-1)], List [Constr 0 [], I (-1)]]
      multiRedPart1 = List [List [witZZ, I 1]]
      multiRedPart2 = List [List [witAA, I 0], List [Constr 0 [], I (-1)], List [Constr 0 [], I (-1)]]
      multiRedBadQty = List [List [Constr 1 [B l2Pol1, B "zz", I 99, List [B leafAA]], I 1], List [witAA, I 0], List [Constr 0 [], I (-1)], List [Constr 0 [], I (-1)]]
      multiRedBadIdx = List [List [witZZ, I 0], List [witAA, I 0], List [Constr 0 [], I (-1)], List [Constr 0 [], I (-1)]]
      multiRedRawL1 = List [List [Constr 1 [B l1Pol1, B "zz", I 15, List [B leafAA]], I 1], List [witAA, I 0], List [Constr 0 [], I (-1)], List [Constr 0 [], I (-1)]]
      multiRedDupIdx = List [List [witZZ, I 1], List [witZZ, I 1]]
      multiRedTooMany = List [List [witZZ, I 1], List [witAA, I 0], List [Constr 0 [], I (-1)], List [Constr 0 [], I (-1)], List [Constr 0 [], I (-1)]]
      origAssetsBadLove =
        Map
          [ (B "", Map [(B "", I 1_000_000)])
          , (B l1Pol1, Map [(B "aa", I 10), (B "zz", I 15)])
          ]
      commBadLove =
        Constr
          0
          [ B depPolicy
          , Constr 0 []
          , depIdAuth
          , I 1500
          , B (blake256 (serialise depPayload))
          , B (blake256 (serialise origAssetsBadLove))
          ]
      txDepValBadLove =
        mkDispYieldTx
          (updateStateD stDepScanMulti [(18, B (serialise commBadLove))])
          (updateStateD stDepValMultiDone [(18, B (serialise commBadLove))])
          []
          []
          []
          (some (Constr 0 [depPayload, origAssetsBadLove]))
      txDepValBadCnt =
        mkDispYieldTx
          (updateStateD stDepScanMulti [(19, I 1)])
          (updateStateD stDepValMultiDone [(19, I 1)])
          []
          []
          []
          (some depOpenMulti)
      txDepValBadKind =
        mkDispYieldTx
          (updateStateD stDepScanMulti [(0, I 0)])
          (updateStateD stDepValMultiDone [(0, I 0)])
          []
          []
          []
          (some depOpenMulti)
      -- Deposit event NFT exclusion guard fixture
      depKey = blake256 (serialise depIdAuth)
      l2DepPol = bridgedL2Pol depPolicy
      leafNft = assetLeafHashM l2DepPol depKey 1
      nftPeaks = peaksOfM [leafNft]
      nftScanCtrlCbor =
        encodeRawItemM . snd $
          mkScanCtrl 7 107 2 0 unprot 2_000_000 73 0 0 0 l2DepPol "" "" 1 nftPeaks (-1) 0 0 (-1) (-1) (-1) 0
      origAssetsNft =
        Map
          [ (B "", Map [(B "", I 2_000_000)])
          , (B depPolicy, Map [(B depKey, I 1)])
          ]
      commNft =
        Constr
          0
          [ B depPolicy
          , Constr 0 []
          , depIdAuth
          , I 1500
          , B (blake256 (serialise depPayload))
          , B (blake256 (serialise origAssetsNft))
          ]
      nftToksSum = mapSumM (prependPair (bytesSum depKey) (uintSum 1) emptyPairSeqM)
      nftValSumM = mapSumM (prependPair (bytesSum "") adaToksSum (prependPair (bytesSum l2DepPol) nftToksSum emptyPairSeqM))
      nftValCtrlDoneCbor = encodeRawItemM . snd $ mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just nftValSumM)
      stDepScanNft = updateStateD stDepScan [(11, B nftScanCtrlCbor), (18, B (serialise commNft)), (19, I 1)]
      stDepValNftDone = updateStateD stDepScanNft [(1, I 10), (12, B nftValCtrlDoneCbor), (15, some (sumD nftValSumM))]
      witNft = Constr 1 [B l2DepPol, B depKey, I 1, List []]
      txDepValEventNft = mkDispYieldTx stDepScanNft stDepValNftDone [] [] [] (some (Constr 0 [depPayload, origAssetsNft]))
      nftRed = List [List [witNft, I 0], List [Constr 0 [], I (-1)], List [Constr 0 [], I (-1)]]
      -- 20. deposit_yields.projection (phase 0 -> 2, and phase 10 -> 8)
      evKeyD = Constr 3 [depIdAuth]
      e2sVal = Constr 0 [I 0, Constr 3 []]
      e2sPhas = mkSingleLeafPair (serialise evKeyD) (serialise e2sVal)
      e2sRoot = countedRoot 5 e2sPhas 1
      stepD = mkStep 0 evKeyD 3 emptyRoot (h32 0xaa) 0 0
      tPhas = mkSingleLeafPair (serialise (I 0)) (serialise stepD)
      tRoot = countedRoot 4 tPhas 1
      depInfoBytes = serialise depInfoAuth
      dPhas = mkSingleLeafPair (serialise depIdAuth) depInfoBytes
      dRoot = countedRoot 3 dPhas 1
      hdrDep = mkHeader defaultHdrCfg {hcDepRoot = dRoot, hcTraceRoot = tRoot, hcE2sRoot = e2sRoot, hcDepCnt = 1}
      projWit = Constr 0 [B (outrefKey (h32 0x7a) 3), B baseOutDesc, List []]
      faultD =
        Constr
          4
          [ Constr
              3
              [ mkRootMem 4 tRoot tPhas 1 (I 0) stepD []
              , mkRootMem 5 e2sRoot e2sPhas 1 evKeyD e2sVal []
              , mkRootMem 3 dRoot dPhas 1 depIdAuth (B depInfoBytes) []
              , projWit
              ]
          ]
      carDepBytes = serialise (Constr 0 [B (blake224 (serialise hdrDep)), hdrDep, faultD])
      carDepHash = blake256 carDepBytes
      stDep0 = updateStateD (initialStateD 1 carDepHash) [(1, I 0)]
      stDep2 =
        updateStateD
          stDep0
          [ (1, I 2)
          , (6, I 1)
          , (7, B outHash)
          , (9, B emptyRoot)
          , (17, I 3)
          , (18, B (serialise depComm))
          , (19, I 0)
          ]
      mkDepProj0Tx orderIn outSt =
        let nm = threadNameForHdr hdrDep
            tx =
              emptyTx
                { inputs = [threadInAt dispatcherHash nm (stepDatum (some stDep0))]
                , referenceInputs = [chunkRefIn chunkRef carDepBytes, hubRefIn, orderIn]
                , outputs = [threadOutAt dispatcherHash nm (stepDatum (some outSt))]
                , validRange = closedRange (hdrEnd + 100) (hdrEnd + 500)
                }
            args = mkYieldArgsD 0 0 (refIdx tx hubRef) 0 [] [refIdx tx chunkRef] [] (refIdx tx histRef) none none none
         in tx {redeemers = [(Spending ownRef, Constr 1 [args])]}
      txDepProj0 = mkDepProj0Tx depOrderIn stDep2
      depLinkMulti =
        Constr
          0
          [ Constr 1 [B depKey]
          , none
          , I 100_000
          , Constr 2 [Constr 0 [depIdAuth, I 1500, Constr 0 [depPayload], I 0, B (bytes 28 0xb0)]]
          ]
      depOrderInMulti =
        TxInInfo histRef $
          TxOut
            depAddr
            (value 2_000_000 [(cs l1Pol1, tn "aa", 10), (cs l1Pol1, tn "zz", 15), (cs depPolicy, tn depKey, 1)])
            (inline depLinkMulti)
            Nothing
      stDep2Multi = updateStateD stDep2 [(18, B (serialise commMulti)), (19, I 2)]
      txDepProj0Multi = mkDepProj0Tx depOrderInMulti stDep2Multi
      txDepProj0MultiBadCnt = mkDepProj0Tx depOrderInMulti (updateStateD stDep2Multi [(19, I 0)])
      stDep10 = updateStateD stDepValDone [(1, I 10), (7, B outHash)]
      stDep8 = updateStateD stDep10 [(1, I 8)]
      txDepProj10 = mkDispYieldTx stDep10 stDep8 [chunkRefIn outChunkRef baseOutCbor] [] [0] (some depOpenD)
      -- Phase 10 staked script+key address & inline datum I 42 projection
      payScriptH = bytes 28 0x2c
      stakeKeyH = bytes 28 0x3d
      stakedScriptAddr =
        Address
          (ScriptCredential (ScriptHash (toBuiltin payScriptH)))
          (Just (StakingHash (PubKeyCredential (PubKeyHash (toBuiltin stakeKeyH)))))
      depInfoStakedDat = Constr 0 [toData stakedScriptAddr, I 0, some (I 42)]
      depPayloadStakedDat = Constr 0 [Constr 0 [depIdAuth, depInfoStakedDat]]
      commStakedDat =
        Constr
          0
          [ B depPolicy
          , Constr 0 []
          , depIdAuth
          , I 1500
          , B (blake256 (serialise depPayloadStakedDat))
          , B (blake256 (serialise origAssetsData))
          ]
      depOpenStakedDat = Constr 0 [depPayloadStakedDat, origAssetsData]
      stakedAddrBytes = "\x10" <> payScriptH <> stakeKeyH
      stakedDatOutCbor = "\xa3\x00\x58\x39" <> stakedAddrBytes <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0\x02\x42\x18\x2a"
      stakedDatOutHash = blake256 stakedDatOutCbor
      stDep10Staked = updateStateD stDep10 [(7, B stakedDatOutHash), (13, I 61), (14, I 69), (18, B (serialise commStakedDat))]
      stDep8Staked = updateStateD stDep10Staked [(1, I 8)]
      txDepProj10Staked = mkDispYieldTx stDep10Staked stDep8Staked [chunkRefIn outChunkRef stakedDatOutCbor] [] [0] (some depOpenStakedDat)
      stakedBadDatCbor = "\xa3\x00\x58\x39" <> stakedAddrBytes <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0\x02\x42\x18\x2b"
      stDep10StakedBad = updateStateD stDep10Staked [(7, B (blake256 stakedBadDatCbor))]
      stDep8StakedBad = updateStateD stDep10StakedBad [(1, I 8)]
      txDepProj10StakedBad = mkDispYieldTx stDep10StakedBad stDep8StakedBad [chunkRefIn outChunkRef stakedBadDatCbor] [] [0] (some depOpenStakedDat)
   in [ yieldGroup
          ledger
          "fraud_proofs/transition_trace/output_step.descriptor"
          dispParam
          [ withdrawCase dispParam "valid Ada-only descriptor claim accepted" Accept emptyTx descClaimOk
          , withdrawCase dispParam "wrong descriptor bytes rejected" Reject emptyTx descClaimBad
          , withdrawCase dispParam "valid inline-datum descriptor claim accepted" Accept emptyTx descClaimDatOk
          , withdrawCase dispParam "inline-datum descriptor mismatch rejected" Reject emptyTx descClaimDatBad
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/output_step.summary"
          dispParam
          [ withdrawCase dispParam "valid Ada-only summary claim accepted" Accept emptyTx sumClaimOk
          , withdrawCase dispParam "wrong summary claim rejected" Reject emptyTx sumClaimBad
          , withdrawCase dispParam "valid inline-datum summary claim accepted" Accept emptyTx sumClaimDatOk
          , withdrawCase dispParam "inline-datum unfinished walk (0 steps) rejected" Reject emptyTx sumClaimDatPaused
          , withdrawCase dispParam "inline-datum bad stack base rejected" Reject emptyTx sumClaimDatBadBase
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/output_scan.scan_output"
          dispParam
          [ withdrawCase dispParam "scans Ada-only output to terminal -> phase 7" Accept txScan (I 0)
          , withdrawCase dispParam "inline-datum 4-step batch stays in phase 2" Accept txScanDatMid (I 0)
          , withdrawCase dispParam "resumes non-empty scan_cbor to terminal -> phase 7" Accept txScanDatResume (I 0)
          , withdrawCase dispParam "wrong phase rejected" Reject txScanBad (I 0)
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/output_value.value_output"
          dispParam
          [ withdrawCase dispParam "folds 0-asset value to terminal -> phase 8" Accept txVal (List baseOutValWitnesses)
          , withdrawCase dispParam "empty witness list rejected" Reject txValEmpty (List [])
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/output_summaries.summaries"
          dispParam
          [ withdrawCase dispParam "summarizes datumless output -> phase 3" Accept txSums (Constr 0 [List [], B "", I 0])
          , withdrawCase dispParam "summarizes inline-datum output in 1 step -> phase 3" Accept txSumsDat datWalk1
          , withdrawCase dispParam "inline-datum 0 steps pauses in phase 8 with Walk checkpoint" Accept txSumsDatPause datWalk0
          , withdrawCase dispParam "resumes inline-datum Walk checkpoint -> phase 3" Accept txSumsDatResume datWalk1
          , withdrawCase dispParam "inline-datum bad stack base rejected" Reject txSumsDat datWalkBadBase
          , withdrawCase dispParam "non-canonical inline datum rejected" Reject txSumsDatNonCanon datWalk1
          , withdrawCase dispParam "wrong phase rejected" Reject txSumsBad (Constr 0 [List [], B "", I 0])
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/output_assembly.assembly"
          dispParam
          [ withdrawCase dispParam "assembles descriptor -> phase 4" Accept txAsm (I 0)
          , withdrawCase dispParam "kind=1 deposit assembles with deposit_index=3 -> phase 9" Accept txAsmDep (I 0)
          , withdrawCase dispParam "kind=1 deposit claiming phase 4 rejected" Reject txAsmDepWrongPhase (I 0)
          , withdrawCase dispParam "kind=1 deposit using output_index instead of deposit_index rejected" Reject txAsmDepWrongIdx (I 0)
          , withdrawCase dispParam "wrong phase rejected" Reject txAsmBad (I 0)
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/deposit_summaries.summaries"
          dispParam
          [ withdrawCase dispParam "summarizes deposit output -> phase 3" Accept txDepSums (Constr 0 [List [], B "", I 0])
          , withdrawCase dispParam "summarizes inline-datum deposit output -> phase 3" Accept txDepSumsDat datWalk1
          , withdrawCase dispParam "inline-datum deposit bad stack base rejected" Reject txDepSumsDat datWalkBadBase
          , withdrawCase dispParam "wrong kind (L2=0) rejected" Reject txDepSumsBadKind (Constr 0 [List [], B "", I 0])
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/deposit_value.value_output"
          dispParam
          [ withdrawCase dispParam "folds Ada-only deposit -> phase 10" Accept txDepVal (List [List [Constr 0 [], I (-1)], List [Constr 0 [], I (-1)]])
          , withdrawCase dispParam "folds 2-asset bridged deposit in 1 batch (unsorted indices) -> phase 10" Accept txDepValMultiFull multiRedFull
          , withdrawCase dispParam "partial 1-asset batch stays in phase 7 with value_cbor" Accept txDepValMultiPart1 multiRedPart1
          , withdrawCase dispParam "resumes non-empty value_cbor to terminal -> phase 10" Accept txDepValMultiPart2 multiRedPart2
          , withdrawCase dispParam "wrong NoWitness index (!= -1) rejected" Reject txDepVal (List [List [Constr 0 [], I 0]])
          , withdrawCase dispParam "wrong bridged asset quantity rejected" Reject txDepValMultiFull multiRedBadQty
          , withdrawCase dispParam "wrong source token index rejected" Reject txDepValMultiFull multiRedBadIdx
          , withdrawCase dispParam "raw unbridged L1 policy id rejected" Reject txDepValMultiFull multiRedRawL1
          , withdrawCase dispParam "duplicate source token index rejected" Reject txDepValMultiPart1 multiRedDupIdx
          , withdrawCase dispParam "batch over 4 witnesses rejected" Reject txDepValMultiFull multiRedTooMany
          , withdrawCase dispParam "lovelace mismatch with deposit source rejected" Reject txDepValBadLove multiRedFull
          , withdrawCase dispParam "asset_count mismatch with deposit_asset_count rejected" Reject txDepValBadCnt multiRedFull
          , withdrawCase dispParam "wrong kind (L2=0) rejected" Reject txDepValBadKind multiRedFull
          , withdrawCase dispParam "bridging deposit event NFT rejected" Reject txDepValEventNft nftRed
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/deposit_yields.projection"
          depProjParams
          [ withdrawCase depProjParams "phase 0 captures deposit history -> phase 2" Accept txDepProj0 (B outHash)
          , withdrawCase depProjParams "phase 0 counts 2 non-Ada bridged assets -> phase 2" Accept txDepProj0Multi (B outHash)
          , withdrawCase depProjParams "phase 0 wrong deposit_asset_count rejected" Reject txDepProj0MultiBadCnt (B outHash)
          , withdrawCase depProjParams "phase 10 verifies empty-value projection skeleton -> phase 8" Accept txDepProj10 (B outHash)
          , withdrawCase depProjParams "phase 10 verifies staked script+key address & inline datum projection -> phase 8" Accept txDepProj10Staked (B stakedDatOutHash)
          , withdrawCase depProjParams "phase 10 rejects mismatched inline datum in projection skeleton" Reject txDepProj10StakedBad (B (blake256 stakedBadDatCbor))
          , withdrawCase depProjParams "wrong phase (phase 2) rejected" Reject (mkDispYieldTx stDep2 stDep8 [] [] [] none) (B outHash)
          ]
      ]

-- =============================================================================
-- 21..25. accepted_transaction_yields.{l2_open,l2_delete,l2_outputs,l2_output_step,l2_replay}

acceptedTxYieldTests :: Ledger -> [TestTree]
acceptedTxYieldTests ledger =
  let -- Custom TxFixture with 1 spend input and 1 whole Ada-only output (baseOutCbor)!
      inp0Item = inputItem (h32 0x7e) 1
      spec1 = baseBody {bInputs = [inp0Item], bOutputs = [baseOutCbor]}
      tf1 = mkTxFixture spec1
      leafL2 = Constr 0 [B tf1.tfTxId, Constr 0 [B tf1.tfCompactNormal, B tf1.tfWitnessSetCbor, B tf1.tfLengthsCbor]]
      evKeyL2 = Constr 2 [B tf1.tfTxId]
      e2sVal = Constr 0 [I 0, Constr 2 []]
      e2sPhas = mkSingleLeafPair (serialise evKeyL2) (serialise e2sVal)
      e2sRoot = countedRoot 5 e2sPhas 1
      preUtxoVal = "old-utxo"
      prePhas = mkSingleLeafPair inp0Item preUtxoVal
      stepL2 = mkStep 0 evKeyL2 2 prePhas (h32 0xaa) 0 0
      tPhas = mkSingleLeafPair (serialise (I 0)) (serialise stepL2)
      tRoot = countedRoot 4 tPhas 1
      l2Phas = mkSingleLeafPair tf1.tfTxId (serialise leafL2)
      l2Root = countedRoot 2 l2Phas 1
      hdrL2 = mkHeader defaultHdrCfg {hcPrevUtxos = prePhas, hcTxsRoot = l2Root, hcTraceRoot = tRoot, hcE2sRoot = e2sRoot, hcL2Cnt = 1}
      faultL2 =
        Constr
          4
          [ Constr
              4
              [ mkRootMem 4 tRoot tPhas 1 (I 0) stepL2 []
              , mkRootMem 5 e2sRoot e2sPhas 1 evKeyL2 e2sVal []
              , mkRootMem 2 l2Root l2Phas 1 (B tf1.tfTxId) (B (serialise leafL2)) []
              ]
          ]
      carBytes = serialise (Constr 0 [B (blake224 (serialise hdrL2)), hdrL2, faultL2])
      carHash = blake256 carBytes

      -- Field walk checkpoints for 1-item inline spend_inputs (field 0) and outputs (field 2)
      inFieldBytes = tf1.tfFields !! 0
      outFieldBytes = tf1.tfFields !! 2
      inTotal = toInteger (BS.length inFieldBytes)
      inStartBytes = walkCheckpoint tf1.tfTxId 0 inTotal 1 0 1
      inStartHash = walkDigest inStartBytes
      inDoneHash = walkDigest (walkCheckpoint tf1.tfTxId 0 inTotal 1 1 inTotal)

      outTotal = toInteger (BS.length outFieldBytes)
      outStartBytes = walkCheckpoint tf1.tfTxId 2 outTotal 1 0 1
      outStartHash = walkDigest outStartBytes
      outDoneHash = walkDigest (walkCheckpoint tf1.tfTxId 2 outTotal 1 1 outTotal)

      inCarriage = Constr 0 [B inFieldBytes]
      outCarriage = Constr 0 [B outFieldBytes]
      inOpening = Constr 0 [B tf1.tfCompactNormal, inCarriage]
      outOpening = Constr 0 [B tf1.tfCompactNormal, outCarriage]

      -- 21. l2_open (phase 0 -> 1)
      st0 = updateStateD (initialStateD 0 carHash) [(1, I 0)]
      st1 =
        updateStateD
          st0
          [ (1, I 1)
          , (3, B tf1.tfTxId)
          , (4, B inStartHash)
          , (9, B prePhas)
          ]
      txOpen = mkDispYieldTx st0 st1 [chunkRefIn chunkRef carBytes] [0] [] none
      txOpenBad = mkDispYieldTx (updateStateD st0 [(1, I 1)]) st1 [chunkRefIn chunkRef carBytes] [0] [] none

      -- 22. l2_delete (phase 1 -> 10, deletes inp0Item -> emptyRoot)
      st10 =
        updateStateD
          st1
          [ (1, I 10)
          , (4, B inDoneHash)
          , (9, B emptyRoot)
          ]
      delWit = Constr 0 [B inp0Item, B preUtxoVal, B "", List []]
      delStepRed = Constr 0 [inOpening, B inStartBytes, List [delWit]]
      txDel = mkDispYieldTx st1 st10 [] [] [] none

      -- 23. l2_outputs (phase 10 -> 11, certifies 1 output in one batch)
      st11 =
        updateStateD
          st10
          [ (1, I 11)
          , (5, B outStartHash)
          , (6, I 1)
          ]
      outsStepRed = Constr 0 [outOpening, B ""]
      txOuts = mkDispYieldTx st10 st11 [] [] [] none

      -- 24. l2_output_step (phase 11 -> 5 via whole replay with descVer + sumVer!)
      outKey0 = outrefKey tf1.tfTxId 0
      postRoot0 = mkSingleLeafPair outKey0 baseOutDesc
      st5 =
        updateStateD
          st11
          [ (1, I 5)
          , (5, B outDoneHash)
          , (8, I 1)
          , (9, B postRoot0)
          ]
      descCred = ScriptCredential (ScriptHash (toBuiltin descVerHash))
      sumCred = ScriptCredential (ScriptHash (toBuiltin sumVerHash))
      descClaim = Constr 0 [I 0, B baseOutCbor, B baseOutDesc, baseOutFacts, baseOutSummaries]
      sumClaim = Constr 0 [B baseOutCbor, baseOutFacts, baseOutSummaries, List baseOutValWitnesses, Constr 0 [List [], B "", I 0]]
      txOutStepWhole =
        let base = mkDispYieldTx st11 st5 [] [] [] none
         in base
              { withdrawals = [(descCred, 0), (sumCred, 0)]
              , redeemers = base.redeemers <> [(Rewarding descCred, descClaim), (Rewarding sumCred, sumClaim)]
              }
      outStepRed = Constr 0 [Constr 0 [outOpening, B outStartBytes], Constr 0 [B outKey0, B baseOutDesc, List []]]
      -- Also test staged path (protected address output -> phase 2)
      protOut = "\xa2\x00\x58\x1d\x68" <> bytes 28 0x1c <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0"
      tfProt = mkTxFixture baseBody {bOutputs = [protOut]}
      protFieldBytes = tfProt.tfFields !! 2
      protTotal = toInteger (BS.length protFieldBytes)
      protStartBytes = walkCheckpoint tfProt.tfTxId 2 protTotal 1 0 1
      protDoneBytes = walkCheckpoint tfProt.tfTxId 2 protTotal 1 1 protTotal
      st11Prot =
        updateStateD
          st10
          [ (1, I 11)
          , (3, B tfProt.tfTxId)
          , (5, B (walkDigest protStartBytes))
          , (6, I 1)
          ]
      st2Prot =
        updateStateD
          st11Prot
          [ (1, I 2)
          , (5, B (walkDigest protDoneBytes))
          , (7, B (blake256 protOut))
          ]
      txOutStepStaged = mkDispYieldTx st11Prot st2Prot [] [] [] none
      protOpening = Constr 0 [B tfProt.tfCompactNormal, Constr 0 [B protFieldBytes]]
      protStepRed = Constr 0 [Constr 0 [protOpening, B protStartBytes], Constr 0 [B "", B "", List []]]

      -- 25. l2_replay (phase 4 L2 insert -> phase 5; deposit phases 9/4/5; and phase 5 mismatch accepted!)
      st4 =
        updateStateD
          st11
          [ (1, I 4)
          , (5, B outDoneHash)
          , (7, B (blake256 baseOutCbor))
          , (16, B baseOutDesc)
          ]
      st5From4 =
        updateStateD
          st4
          [ (1, I 5)
          , (7, B "")
          , (8, I 1)
          , (9, B postRoot0)
          , (10, Constr 0 [List []])
          , (11, B "")
          , (12, B "")
          , (13, I 0)
          , (14, I 0)
          , (15, none)
          , (16, B "")
          ]
      txReplay4 = mkDispYieldTx st4 st5From4 [] [] [] none
      insWit4 = Constr 0 [B outKey0, B baseOutDesc, List []]
      txReplay5 = mkDispYieldTx st5 st5 [chunkRefIn chunkRef carBytes] [0] [] none
      -- Phase 5 reject when root matches step.post_utxos_root (h32 0xaa)
      st5Match = updateStateD st5 [(9, B (h32 0xaa))]
      txReplay5Match = mkDispYieldTx st5Match st5Match [chunkRefIn chunkRef carBytes] [0] [] none
      -- Deposit replay (kind=1): phase 9 -> 4, phase 4 -> 5, phase 5 accept/reject
      evKeyDep = Constr 3 [depIdAuth]
      e2sValDep = Constr 0 [I 0, Constr 3 []]
      e2sPhasDep = mkSingleLeafPair (serialise evKeyDep) (serialise e2sValDep)
      e2sRootDep = countedRoot 5 e2sPhasDep 1
      stepDep = mkStep 0 evKeyDep 3 emptyRoot (h32 0xaa) 0 0
      tPhasDep = mkSingleLeafPair (serialise (I 0)) (serialise stepDep)
      tRootDep = countedRoot 4 tPhasDep 1
      depInfoBytes = serialise depInfoAuth
      dPhasDep = mkSingleLeafPair (serialise depIdAuth) depInfoBytes
      dRootDep = countedRoot 3 dPhasDep 1
      hdrDep = mkHeader defaultHdrCfg {hcDepRoot = dRootDep, hcTraceRoot = tRootDep, hcE2sRoot = e2sRootDep, hcDepCnt = 1}
      depProjKey = outrefKey (h32 0x7a) 3
      depProjWit = Constr 0 [B depProjKey, B baseOutDescAt3, List []]
      faultDep =
        Constr
          4
          [ Constr
              3
              [ mkRootMem 4 tRootDep tPhasDep 1 (I 0) stepDep []
              , mkRootMem 5 e2sRootDep e2sPhasDep 1 evKeyDep e2sValDep []
              , mkRootMem 3 dRootDep dPhasDep 1 depIdAuth (B depInfoBytes) []
              , depProjWit
              ]
          ]
      carDepBytes = serialise (Constr 0 [B (blake224 (serialise hdrDep)), hdrDep, faultDep])
      carDepHash = blake256 carDepBytes
      stDep9 =
        updateStateD
          (initialStateD 1 carDepHash)
          [ (1, I 9)
          , (6, I 1)
          , (7, B (blake256 baseOutCbor))
          , (8, I 0)
          , (9, B emptyRoot)
          , (16, B baseOutDescAt3)
          , (17, I 3)
          ]
      stDep4 = updateStateD stDep9 [(1, I 4)]
      depPostRoot = mkSingleLeafPair depProjKey baseOutDescAt3
      stDep5 =
        updateStateD
          stDep4
          [ (1, I 5)
          , (7, B "")
          , (8, I 1)
          , (9, B depPostRoot)
          , (10, Constr 0 [List []])
          , (11, B "")
          , (12, B "")
          , (13, I 0)
          , (14, I 0)
          , (15, none)
          , (16, B "")
          ]
      stDep5Match = updateStateD stDep5 [(9, B (h32 0xaa))]
      txReplayDep9 = mkDispYieldTx stDep9 stDep4 [chunkRefIn chunkRef carDepBytes] [0] [] none
      txReplayDep9BadDesc =
        mkDispYieldTx
          (updateStateD stDep9 [(16, B baseOutDesc)])
          (updateStateD stDep4 [(16, B baseOutDesc)])
          [chunkRefIn chunkRef carDepBytes]
          [0]
          []
          none
      txReplayDep9BadKind =
        mkDispYieldTx
          (updateStateD stDep9 [(0, I 0)])
          (updateStateD stDep4 [(0, I 0)])
          [chunkRefIn chunkRef carDepBytes]
          [0]
          []
          none
      txReplayDep4 = mkDispYieldTx stDep4 stDep5 [chunkRefIn chunkRef carDepBytes] [0] [] none
      txReplayDep5 = mkDispYieldTx stDep5 stDep5 [chunkRefIn chunkRef carDepBytes] [0] [] none
      txReplayDep5Match = mkDispYieldTx stDep5Match stDep5Match [chunkRefIn chunkRef carDepBytes] [0] [] none
   in [ yieldGroup
          ledger
          "fraud_proofs/transition_trace/accepted_transaction_yields.l2_open"
          l2CertParams
          [ withdrawCase l2CertParams "phase 0 opens L2 spend_inputs walk -> phase 1" Accept txOpen inCarriage
          , withdrawCase l2CertParams "wrong phase rejected" Reject txOpenBad inCarriage
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/accepted_transaction_yields.l2_delete"
          l2CertParams
          [ withdrawCase l2CertParams "phase 1 deletes spend input -> phase 10" Accept txDel delStepRed
          , withdrawCase l2CertParams "empty witness list rejected" Reject txDel (Constr 0 [inOpening, B inStartBytes, List []])
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/accepted_transaction_yields.l2_outputs"
          l2CertParams
          [ withdrawCase l2CertParams "phase 10 certifies outputs -> phase 11" Accept txOuts outsStepRed
          , withdrawCase l2CertParams "non-empty initial checkpoint rejected" Reject txOuts (Constr 0 [outOpening, B "x"])
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/accepted_transaction_yields.l2_output_step"
          l2OutStepParams
          [ withdrawCase l2OutStepParams "whole Ada-only output -> phase 5 via verifiers" Accept txOutStepWhole outStepRed
          , withdrawCase l2OutStepParams "protected-address output -> staged phase 2" Accept txOutStepStaged protStepRed
          , withdrawCase l2OutStepParams "missing verifier withdrawal rejected" Reject (mkDispYieldTx st11 st5 [] [] [] none) outStepRed
          ]
      , yieldGroup
          ledger
          "fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay"
          dispParam
          [ withdrawCase dispParam "phase 4 inserts L2 descriptor -> phase 5" Accept txReplay4 insWit4
          , withdrawCase dispParam "phase 5 root mismatch accepted" Accept txReplay5 (I 0)
          , withdrawCase dispParam "phase 5 matching root rejected" Reject txReplay5Match (I 0)
          , withdrawCase dispParam "phase 9 verifies deposit projection key & descriptor -> phase 4" Accept txReplayDep9 (I 0)
          , withdrawCase dispParam "phase 9 rejects mismatched deposit descriptor" Reject txReplayDep9BadDesc (I 0)
          , withdrawCase dispParam "phase 9 rejects non-deposit kind (kind=0)" Reject txReplayDep9BadKind (I 0)
          , withdrawCase dispParam "phase 4 inserts deposit projection witness -> phase 5" Accept txReplayDep4 (I 0)
          , withdrawCase dispParam "phase 5 deposit root mismatch accepted" Accept txReplayDep5 (I 0)
          , withdrawCase dispParam "phase 5 deposit matching root rejected" Reject txReplayDep5Match (I 0)
          ]
      ]

-- =============================================================================
-- 26. StructuredDataCarriage + real 64-depth Branch MPF budget & E2E tests

assertAcceptBudget :: Text -> [Data] -> ScriptContext -> Integer -> Integer -> IO ()
assertAcceptBudget title ps ctx maxCpu maxMem =
  case Map.lookup title preprodScripts of
    Nothing -> assertFailure ("missing script: " <> Text.unpack title)
    Just script ->
      case evaluated script (ps <> [toData ctx]) of
        (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())), ExBudget cpu mem) -> do
          let c = units cpu
              m = units mem
          assertBool
            (Text.unpack title <> ": CPU " <> show c <> " exceeds cap " <> show maxCpu)
            (c < maxCpu)
          assertBool
            (Text.unpack title <> ": MEM " <> show m <> " exceeds cap " <> show maxMem)
            (m < maxMem)
        (_, ExBudget cpu mem) ->
          assertFailure
            (Text.unpack title <> ": expected Accept, got Reject (cpu=" <> show (units cpu) <> ", mem=" <> show (units mem) <> ")")

assertRejectScript :: Text -> [Data] -> ScriptContext -> IO ()
assertRejectScript title ps ctx =
  case Map.lookup title preprodScripts of
    Nothing -> assertFailure ("missing script: " <> Text.unpack title)
    Just script ->
      case evaluated script (ps <> [toData ctx]) of
        (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())), _) ->
          assertFailure (Text.unpack title <> ": expected Reject, got Accept")
        _ -> pure ()

mkTailProofTree :: Integer -> (TxOutRef -> Integer) -> TxOutRef -> [TxOutRef] -> Data
mkTailProofTree ctorTag idxOf rHead rProofs =
  let proofTree = case rProofs of
        [r] -> sdcRef (idxOf r)
        rs -> sdcListParts (sdcRef . idxOf <$> rs)
   in sdcConstr ctorTag (sdcListParts [sdcRef (idxOf rHead), sdcListItems [proofTree]])

directCarriedFinalizeTx :: Data -> [TxInInfo] -> Tx
directCarriedFinalizeTx hdr refs =
  let name = threadNameForHdr hdr
      hHash = blake224 (serialise hdr)
      datum = stepDatum (some (Constr 1 [B hHash]))
   in emptyTx
        { inputs = [threadInAt ownHash name datum]
        , referenceInputs = refs
        , outputs = [proofOut name]
        , mint =
            [ (ttRoles.threadPolicy, tn name, -1)
            , (ttRoles.proofPolicy, tn name, 1)
            ]
        , redeemers =
            [ (Minting ttRoles.threadPolicy, Constr 1 [B name])
            , (Minting ttRoles.proofPolicy, Constr 0 [B name, I 0])
            ]
        }

directCarriedSpendCtx :: Data -> [TxInInfo] -> (Tx -> Data) -> ScriptContext
directCarriedSpendCtx hdr refs mkEvidence =
  let tx = directCarriedFinalizeTx hdr refs
      red =
        Constr
          1
          [ Constr
              0
              [ I (inputAt tx)
              , I (outIdx ttRoles.proofAddress tx)
              , I 0
              , I (redeemerAt tx (Minting ttRoles.proofPolicy))
              , mkEvidence tx
              ]
          ]
   in spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef

mkDispYieldCarrierTx :: Data -> Data -> [TxInInfo] -> (Tx -> Data) -> [Integer] -> Data -> Tx
mkDispYieldCarrierTx curState nextState refs mkCarrier oIdxs depOpenOpt =
  let nm = bytes 32 0xaa
      tx =
        emptyTx
          { inputs = [threadInAt dispatcherHash nm (stepDatum (some curState))]
          , referenceInputs = refs
          , outputs = [threadOutAt dispatcherHash nm (stepDatum (some nextState))]
          }
      args = mkYieldArgsCarrierD 0 0 0 0 [] (mkCarrier tx) oIdxs 0 none depOpenOpt none
   in tx {redeemers = [(Spending ownRef, Constr 1 [args])]}

rewardCtxFor :: Tx -> Data -> ScriptContext
rewardCtxFor tx red =
  let tx' =
        tx
          { withdrawals = (yieldCred, 0) : tx.withdrawals
          , redeemers = (Rewarding yieldCred, red) : tx.redeemers
          }
   in rewardingContext tx' yieldCred

structuredCarriageDepth64Tests :: TestTree
structuredCarriageDepth64Tests =
  let maxCpu :: Integer
      maxCpu = 8_000_000_000
      maxMem :: Integer
      maxMem = 12_000_000

      -- ---- 1. Hero test: 4 x 64-depth Branch MPF ValidWithdrawalTransition (~35 KB) ----
      evKeyW = Constr 0 [wdrIdAuth]
      e2sValW = Constr 0 [I 0, Constr 0 []]
      utxoKey = outrefKey (h32 0x7e) 1
      utxoVal = "desc-bytes"
      nWT = mkBranch64Neighbors 0x11
      nWE = mkBranch64Neighbors 0x22
      nWS = mkBranch64Neighbors 0x33
      nWU = mkBranch64Neighbors 0x44
      stepsWT = mkBranch64Steps nWT
      stepsWE = mkBranch64Steps nWE
      stepsWS = mkBranch64Steps nWS
      stepsWU = mkBranch64Steps nWU
      (preUtxosW, expPostUtxosW) = mkBranch64DeleteRoots utxoKey utxoVal nWU
      mkWdFixture postClaim =
        let stepW = mkStep 0 evKeyW 0 preUtxosW postClaim 0 0
            tPhasW = mkBranch64Root (serialise (I 0)) (serialise stepW) nWT
            tRootW = countedRoot 4 tPhasW 1
            e2sPhasW = mkBranch64Root (serialise evKeyW) (serialise e2sValW) nWE
            e2sRootW = countedRoot 5 e2sPhasW 1
            wPhasW = mkBranch64Root (serialise wdrIdAuth) (serialise wdrInfoValid) nWS
            wRootW = countedRoot 0 wPhasW 1
            hdrW =
              mkHeader
                defaultHdrCfg
                  { hcPrevUtxos = preUtxosW
                  , hcWdRoot = wRootW
                  , hcTraceRoot = tRootW
                  , hcE2sRoot = e2sRootW
                  , hcWdCnt = 1
                  }
            hHashW = blake224 (serialise hdrW)
            -- 1-ref-per-64-step-proof refs
            rEnv = refAt 0xd0 0
            rTpH = refAt 0xd0 1
            rTpP = refAt 0xd0 2
            rE2H = refAt 0xd0 3
            rE2P = refAt 0xd0 4
            rSmH = refAt 0xd0 5
            rSmP = refAt 0xd0 6
            rDlH = refAt 0xd0 7
            rDlP = refAt 0xd0 8
            refsSingle =
              [ dataRefIn rEnv (List [B hHashW, hdrW])
              , dataRefIn rTpH (List [Constr 4 [], B tRootW, B tPhasW, I 1, I 0, stepW])
              , dataRefIn rTpP (List stepsWT)
              , dataRefIn rE2H (List [Constr 5 [], B e2sRootW, B e2sPhasW, I 1, evKeyW, e2sValW])
              , dataRefIn rE2P (List stepsWE)
              , dataRefIn rSmH (List [Constr 0 [], B wRootW, B wPhasW, I 1, wdrIdAuth, wdrInfoValid])
              , dataRefIn rSmP (List stepsWS)
              , dataRefIn rDlH (List [B utxoKey, B utxoVal, B ""])
              , dataRefIn rDlP (List stepsWU)
              ]
            mkEvSingle tx =
              let idx = refIdx tx
                  tpT = mkTailProofTree 0 idx rTpH [rTpP]
                  e2T = mkTailProofTree 0 idx rE2H [rE2P]
                  smT = mkTailProofTree 0 idx rSmH [rSmP]
                  dlT = mkTailProofTree 0 idx rDlH [rDlP]
                  faultT = sdcConstr 4 (sdcListItems [sdcConstr 0 (sdcListItems [tpT, e2T, smT, dlT])])
               in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx rEnv), sdcListItems [faultT]]))
            -- 2x32-step ListParts chunked refs (each proof chunk <= 4.3 KB)
            rTpA = refAt 0xd1 0
            rTpB = refAt 0xd1 1
            rE2A = refAt 0xd1 2
            rE2B = refAt 0xd1 3
            rSmA = refAt 0xd1 4
            rSmB = refAt 0xd1 5
            rDlA = refAt 0xd1 6
            rDlB = refAt 0xd1 7
            refsSplit =
              [ dataRefIn rEnv (List [B hHashW, hdrW])
              , dataRefIn rTpH (List [Constr 4 [], B tRootW, B tPhasW, I 1, I 0, stepW])
              , dataRefIn rTpA (List (take 32 stepsWT))
              , dataRefIn rTpB (List (drop 32 stepsWT))
              , dataRefIn rE2H (List [Constr 5 [], B e2sRootW, B e2sPhasW, I 1, evKeyW, e2sValW])
              , dataRefIn rE2A (List (take 32 stepsWE))
              , dataRefIn rE2B (List (drop 32 stepsWE))
              , dataRefIn rSmH (List [Constr 0 [], B wRootW, B wPhasW, I 1, wdrIdAuth, wdrInfoValid])
              , dataRefIn rSmA (List (take 32 stepsWS))
              , dataRefIn rSmB (List (drop 32 stepsWS))
              , dataRefIn rDlH (List [B utxoKey, B utxoVal, B ""])
              , dataRefIn rDlA (List (take 32 stepsWU))
              , dataRefIn rDlB (List (drop 32 stepsWU))
              ]
            mkEvSplit tx =
              let idx = refIdx tx
                  tpT = mkTailProofTree 0 idx rTpH [rTpA, rTpB]
                  e2T = mkTailProofTree 0 idx rE2H [rE2A, rE2B]
                  smT = mkTailProofTree 0 idx rSmH [rSmA, rSmB]
                  dlT = mkTailProofTree 0 idx rDlH [rDlA, rDlB]
                  faultT = sdcConstr 4 (sdcListItems [sdcConstr 0 (sdcListItems [tpT, e2T, smT, dlT])])
               in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx rEnv), sdcListItems [faultT]]))
            fullFlatProof =
              Constr
                0
                [ B hHashW
                , hdrW
                , Constr
                    4
                    [ Constr
                        0
                        [ mkRootMem 4 tRootW tPhasW 1 (I 0) stepW stepsWT
                        , mkRootMem 5 e2sRootW e2sPhasW 1 evKeyW e2sValW stepsWE
                        , mkRootMem 0 wRootW wPhasW 1 wdrIdAuth wdrInfoValid stepsWS
                        , Constr 0 [B utxoKey, B utxoVal, B "", List stepsWU]
                        ]
                    ]
                ]
         in (hdrW, hHashW, refsSingle, mkEvSingle, refsSplit, mkEvSplit, fullFlatProof)

      (hdrWd, hHashWd, wdRefsSingle, wdMkEvSingle, wdRefsSplit, wdMkEvSplit, wdFullFlat) = mkWdFixture (h32 0x99)
      (hdrWdMatch, _, wdRefsMatch, wdMkEvMatch, _, _, _) = mkWdFixture expPostUtxosW

      wdRouteTx =
        emptyTx
          { inputs = [threadInAt ownHash (threadNameForHdr hdrWd) (stepDatum none)]
          , referenceInputs = wdRefsSingle
          , outputs = [threadOutAt (finalHashes !! 2) (threadNameForHdr hdrWd) (stepDatum (some (Constr 1 [B hHashWd])))]
          , signatories = [prover]
          }
      wdRouteRed = Constr 1 [Constr 1 [I (inputAt wdRouteTx), I 0, wdMkEvSingle wdRouteTx]]
      wdRouteCtx = spendingContext wdRouteTx {redeemers = [(Spending ownRef, wdRouteRed)]} ownRef

      wdBadHashTx =
        let nm = threadNameForHdr hdrWd
            base = directCarriedFinalizeTx hdrWd wdRefsSingle
         in base {inputs = [threadInAt ownHash nm (stepDatum (some (Constr 1 [B (hash28 0xff)])))]}
      wdBadHashRed =
        Constr
          1
          [ Constr
              0
              [ I (inputAt wdBadHashTx)
              , I (outIdx ttRoles.proofAddress wdBadHashTx)
              , I 0
              , I (redeemerAt wdBadHashTx (Minting ttRoles.proofPolicy))
              , wdMkEvSingle wdBadHashTx
              ]
          ]
      wdBadHashCtx = spendingContext wdBadHashTx {redeemers = (Spending ownRef, wdBadHashRed) : wdBadHashTx.redeemers} ownRef

      -- ---- 2. Other 5 direct finals under 64-depth Branch MPF via StructuredDataCarriage ----
      -- 2a. control_v1: TraceLinkFault (2 x 64-depth shared traceRoot)
      stepCL = mkStep 0 evKeyW 0 emptyRoot (h32 0x11) 0 0
      stepCU = mkStep 1 (Constr 3 [depIdAuth]) 3 (h32 0x22) emptyRoot 0 0
      (tPhasCL, stepsCL, stepsCU) =
        mkTwoLeafBranch64Roots
          (serialise (I 0))
          (serialise stepCL)
          (mkBranch64Neighbors 0x71)
          (serialise (I 1))
          (serialise stepCU)
          (mkBranch64Neighbors 0x72)
      tRootCL = countedRoot 4 tPhasCL 2
      hdrCtrl = mkHeader defaultHdrCfg {hcTraceRoot = tRootCL, hcWdCnt = 1, hcDepCnt = 1}
      hHashCtrl = blake224 (serialise hdrCtrl)
      rCEnv = refAt 0xd2 0
      rCLH = refAt 0xd2 1
      rCLP = refAt 0xd2 2
      rCUH = refAt 0xd2 3
      rCUP = refAt 0xd2 4
      ctrlRefs =
        [ dataRefIn rCEnv (List [B hHashCtrl, hdrCtrl])
        , dataRefIn rCLH (List [Constr 4 [], B tRootCL, B tPhasCL, I 2, I 0, stepCL])
        , dataRefIn rCLP (List stepsCL)
        , dataRefIn rCUH (List [Constr 4 [], B tRootCL, B tPhasCL, I 2, I 1, stepCU])
        , dataRefIn rCUP (List stepsCU)
        ]
      ctrlMkEv tx =
        let idx = refIdx tx
            lT = mkTailProofTree 0 idx rCLH [rCLP]
            uT = mkTailProofTree 0 idx rCUH [rCUP]
            faultT = sdcConstr 1 (sdcListItems [sdcConstr 0 (sdcListItems [lT, uT])])
         in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx rCEnv), sdcListItems [faultT]]))

      -- 2b. source_v1: SourcePhaseMismatch (2 x 64-depth: trace + WithdrawalKeyOpening)
      stepSP = mkStep 0 evKeyW 3 emptyRoot emptyRoot 0 0
      nSPT = mkBranch64Neighbors 0x73
      nSPW = mkBranch64Neighbors 0x74
      tPhasSP = mkBranch64Root (serialise (I 0)) (serialise stepSP) nSPT
      tRootSP = countedRoot 4 tPhasSP 1
      wPhasSP = mkBranch64Root (serialise wdrIdAuth) (serialise wdrInfoValid) nSPW
      wRootSP = countedRoot 0 wPhasSP 1
      hdrSrc = mkHeader defaultHdrCfg {hcWdRoot = wRootSP, hcTraceRoot = tRootSP, hcWdCnt = 1}
      hHashSrc = blake224 (serialise hdrSrc)
      rSEnv = refAt 0xd3 0
      rSTH = refAt 0xd3 1
      rSTP = refAt 0xd3 2
      rSKH = refAt 0xd3 3
      rSKP = refAt 0xd3 4
      srcRefs =
        [ dataRefIn rSEnv (List [B hHashSrc, hdrSrc])
        , dataRefIn rSTH (List [Constr 4 [], B tRootSP, B tPhasSP, I 1, I 0, stepSP])
        , dataRefIn rSTP (List (mkBranch64Steps nSPT))
        , dataRefIn rSKH (List [wdrIdAuth, B (blake256 (serialise wdrInfoValid)), B wPhasSP])
        , dataRefIn rSKP (List (mkBranch64Steps nSPW))
        ]
      srcMkEv tx =
        let idx = refIdx tx
            tpT = mkTailProofTree 0 idx rSTH [rSTP]
            skT = mkTailProofTree 0 idx rSKH [rSKP]
            faultT = sdcConstr 3 (sdcListItems [sdcConstr 2 (sdcListItems [tpT, skT])])
         in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx rSEnv), sdcListItems [faultT]]))

      -- 2c. forced_v1: InvalidForcedTransactionNoOpTransition (3 x 64-depth)
      evKeyF = Constr 1 [txOrderIdAuth]
      e2sValF = Constr 0 [I 0, Constr 1 []]
      stepF = mkStep 0 evKeyF 1 emptyRoot (h32 0x77) 0 0
      nFT = mkBranch64Neighbors 0x75
      nFE = mkBranch64Neighbors 0x76
      nFS = mkBranch64Neighbors 0x77
      tPhasF = mkBranch64Root (serialise (I 0)) (serialise stepF) nFT
      tRootF = countedRoot 4 tPhasF 1
      e2sPhasF = mkBranch64Root (serialise evKeyF) (serialise e2sValF) nFE
      e2sRootF = countedRoot 5 e2sPhasF 1
      fPhasI = mkBranch64Root (serialise txOrderIdAuth) (serialise forcedLeafInvalid) nFS
      fRootI = countedRoot 1 fPhasI 1
      hdrFor = mkHeader defaultHdrCfg {hcForcedRoot = fRootI, hcTraceRoot = tRootF, hcE2sRoot = e2sRootF, hcForcedCnt = 1}
      hHashFor = blake224 (serialise hdrFor)
      rFEnv = refAt 0xd4 0
      rFTH = refAt 0xd4 1
      rFTP = refAt 0xd4 2
      rFEH = refAt 0xd4 3
      rFEP = refAt 0xd4 4
      rFSH = refAt 0xd4 5
      rFSP = refAt 0xd4 6
      forRefs =
        [ dataRefIn rFEnv (List [B hHashFor, hdrFor])
        , dataRefIn rFTH (List [Constr 4 [], B tRootF, B tPhasF, I 1, I 0, stepF])
        , dataRefIn rFTP (List (mkBranch64Steps nFT))
        , dataRefIn rFEH (List [Constr 5 [], B e2sRootF, B e2sPhasF, I 1, evKeyF, e2sValF])
        , dataRefIn rFEP (List (mkBranch64Steps nFE))
        , dataRefIn rFSH (List [Constr 1 [], B fRootI, B fPhasI, I 1, txOrderIdAuth, forcedLeafInvalid])
        , dataRefIn rFSP (List (mkBranch64Steps nFS))
        ]
      forMkEv tx =
        let idx = refIdx tx
            tpT = mkTailProofTree 0 idx rFTH [rFTP]
            e2T = mkTailProofTree 0 idx rFEH [rFEP]
            smT = mkTailProofTree 0 idx rFSH [rFSP]
            faultT = sdcConstr 4 (sdcListItems [sdcConstr 2 (sdcListItems [tpT, e2T, smT])])
         in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx rFEnv), sdcListItems [faultT]]))

      -- 2d. duplicate_v1: DuplicateTraceEvent (2 x 64-depth shared traceRoot)
      stepD0 = mkStep 0 evKeyW 0 emptyRoot emptyRoot 0 0
      stepD1 = mkStep 1 evKeyW 0 emptyRoot emptyRoot 0 0
      (tPhasDup, stepsDup0, stepsDup1) =
        mkTwoLeafBranch64Roots
          (serialise (I 0))
          (serialise stepD0)
          (mkBranch64Neighbors 0x78)
          (serialise (I 1))
          (serialise stepD1)
          (mkBranch64Neighbors 0x79)
      tRootDup = countedRoot 4 tPhasDup 2
      hdrDup = mkHeader defaultHdrCfg {hcTraceRoot = tRootDup, hcWdCnt = 2}
      hHashDup = blake224 (serialise hdrDup)
      rDEnv = refAt 0xd5 0
      rD0H = refAt 0xd5 1
      rD0P = refAt 0xd5 2
      rD1H = refAt 0xd5 3
      rD1P = refAt 0xd5 4
      dupRefs =
        [ dataRefIn rDEnv (List [B hHashDup, hdrDup])
        , dataRefIn rD0H (List [Constr 4 [], B tRootDup, B tPhasDup, I 2, I 0, stepD0])
        , dataRefIn rD0P (List stepsDup0)
        , dataRefIn rD1H (List [Constr 4 [], B tRootDup, B tPhasDup, I 2, I 1, stepD1])
        , dataRefIn rD1P (List stepsDup1)
        ]
      dupMkEv tx =
        let idx = refIdx tx
            lT = mkTailProofTree 0 idx rD0H [rD0P]
            rT = mkTailProofTree 0 idx rD1H [rD1P]
            faultT = sdcConstr 6 (sdcListItems [lT, rT])
         in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx rDEnv), sdcListItems [faultT]]))

      -- 2e. l1_event_v1 + l1_event_yield.timing (64-depth OmittedDueDeposit non-membership)
      nL1D = mkBranch64Neighbors 0x7a
      dPhasNm = mkBranch64NonMemRoot (serialise depIdAuth) nL1D
      dRootNm = countedRoot 3 dPhasNm 1
      hdrL1Dep = mkHeader defaultHdrCfg {hcDepRoot = dRootNm, hcDepCnt = 1}
      hHashL1Dep = blake224 (serialise hdrL1Dep)
      depPayload = Constr 0 [Constr 0 [depIdAuth, depInfoAuth]]
      (depOrderIn, depComm) = mkOrderRefIn depPolicy depAddr depPayload 1500
      rL1Env = refAt 0xd6 0
      rL1NmH = refAt 0xd6 1
      rL1NmP = refAt 0xd6 2
      l1DepRefs =
        [ dataRefIn rL1Env (List [B hHashL1Dep, hdrL1Dep])
        , dataRefIn rL1NmH (List [Constr 3 [], B dRootNm, B dPhasNm, I 1, depIdAuth])
        , dataRefIn rL1NmP (List (mkBranch64Steps nL1D))
        ]
      l1DepMkEv tx =
        let idx = refIdx tx
            nmT = mkTailProofTree 0 idx rL1NmH [rL1NmP]
            faultT = sdcConstr 5 (sdcListItems [sdcConstr 0 (sdcListItems [nmT])])
         in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx rL1Env), sdcListItems [faultT]]))
      yHashL1 = bytes 28 0xe3
      yCredL1 = ScriptCredential (ScriptHash (toBuiltin yHashL1))
      l1DepV1Ctx =
        let nm = threadNameForHdr hdrL1Dep
            sqIn = TxInInfo sqRef (sqNodeOut sqHash hdrL1Dep catchUpBlockTime (some (B nm)))
            tx =
              emptyTx
                { inputs = [threadInAt ownHash nm (stepDatum (some (Constr 1 [B hHashL1Dep, I 0])))]
                , referenceInputs = [hubRefIn, sqIn, yieldRefIn l1EventYieldRole yHashL1] <> l1DepRefs
                , outputs = [proofOut nm]
                , validRange = closedRange (catchUpBlockTime + 100) (catchUpBlockTime + 500)
                , mint = [(ttRoles.threadPolicy, tn nm, -1), (ttRoles.proofPolicy, tn nm, 1)]
                , withdrawals = [(yCredL1, 0)]
                , redeemers =
                    [ (Minting ttRoles.threadPolicy, Constr 1 [B nm])
                    , (Minting ttRoles.proofPolicy, Constr 0 [B nm, I 0])
                    , (Rewarding yCredL1, I 0)
                    ]
                }
            red =
              Constr
                1
                [ mkL1EventCarriedArgsD
                    (inputAt tx)
                    (outIdx ttRoles.proofAddress tx)
                    (refIdx tx hubRef)
                    (redeemerAt tx (Minting ttRoles.proofPolicy))
                    0
                    none
                    (Constr 1 [I (refIdx tx sqRef)])
                    (refIdx tx yieldRef)
                    (l1DepMkEv tx)
                ]
         in spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef
      mkL1TimingCarriedCtx wTagInDatum =
        let nm = threadNameForHdr hdrL1Dep
            tx =
              emptyTx
                { inputs = [threadInAt dispatcherHash nm (stepDatum (some (Constr 1 [B hHashL1Dep, I wTagInDatum])))]
                , referenceInputs = [hubRefIn, depOrderIn] <> l1DepRefs
                , validRange = closedRange (hdrEnd + 100) (hdrEnd + 500)
                }
            red =
              Constr
                1
                [ mkL1EventCarriedArgsD
                    0
                    0
                    (refIdx tx hubRef)
                    0
                    (refIdx tx histRef)
                    none
                    (I 0)
                    0
                    (l1DepMkEv tx)
                ]
         in rewardCtxFor tx {redeemers = [(Spending ownRef, red)]} (I 0)

      -- 2f. l1_event_v1 + l1_event_yield.forced_timing (64-depth OutOfWindowForcedTransaction)
      nL1F = mkBranch64Neighbors 0x7b
      fPhasOow = mkBranch64Root (serialise txOrderIdAuth) (serialise forcedLeafValid) nL1F
      fRootOow = countedRoot 1 fPhasOow 1
      hdrL1For = mkHeader defaultHdrCfg {hcForcedRoot = fRootOow, hcForcedCnt = 1}
      hHashL1For = blake224 (serialise hdrL1For)
      rL1FEnv = refAt 0xd7 0
      rL1FWH = refAt 0xd7 1
      rL1FMH = refAt 0xd7 2
      rL1FMP = refAt 0xd7 3
      l1ForRefs =
        [ dataRefIn rL1FEnv (List [B hHashL1For, hdrL1For])
        , dataRefIn rL1FWH (List [I 0, B txOrderAssetName, Constr 0 []])
        , dataRefIn rL1FMH (List [Constr 1 [], B fRootOow, B fPhasOow, I 1, txOrderIdAuth, forcedLeafValid])
        , dataRefIn rL1FMP (List (mkBranch64Steps nL1F))
        ]
      l1ForMkEv tx =
        let idx = refIdx tx
            smT = mkTailProofTree 0 idx rL1FMH [rL1FMP]
            witT = sdcConstr 2 (sdcListParts [sdcRef (idx rL1FWH), sdcListItems [smT]])
            faultT = sdcConstr 7 (sdcListItems [witT])
         in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx rL1FEnv), sdcListItems [faultT]]))
      l1ForV1Ctx =
        let nm = threadNameForHdr hdrL1For
            sqIn = TxInInfo sqRef (sqNodeOut sqHash hdrL1For catchUpBlockTime (some (B nm)))
            tx =
              emptyTx
                { inputs = [threadInAt ownHash nm (stepDatum (some (Constr 1 [B hHashL1For, I 2])))]
                , referenceInputs = [hubRefIn, sqIn, yieldRefIn forcedEventYieldRole yHashL1] <> l1ForRefs
                , outputs = [proofOut nm]
                , validRange = closedRange (catchUpBlockTime + 100) (catchUpBlockTime + 500)
                , mint = [(ttRoles.threadPolicy, tn nm, -1), (ttRoles.proofPolicy, tn nm, 1)]
                , withdrawals = [(yCredL1, 0)]
                , redeemers =
                    [ (Minting ttRoles.threadPolicy, Constr 1 [B nm])
                    , (Minting ttRoles.proofPolicy, Constr 0 [B nm, I 0])
                    , (Rewarding yCredL1, I 0)
                    ]
                }
            red =
              Constr
                1
                [ mkL1EventCarriedArgsD
                    (inputAt tx)
                    (outIdx ttRoles.proofAddress tx)
                    (refIdx tx hubRef)
                    (redeemerAt tx (Minting ttRoles.proofPolicy))
                    0
                    none
                    (Constr 1 [I (refIdx tx sqRef)])
                    (refIdx tx yieldRef)
                    (l1ForMkEv tx)
                ]
         in spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef
      l1ForTimingCtx =
        let nm = threadNameForHdr hdrL1For
            tx =
              emptyTx
                { inputs = [threadInAt dispatcherHash nm (stepDatum (some (Constr 1 [B hHashL1For, I 2])))]
                , referenceInputs = [hubRefIn, txOrderRefIn 2500] <> l1ForRefs
                }
            red =
              Constr
                1
                [ mkL1EventCarriedArgsD
                    0
                    0
                    (refIdx tx hubRef)
                    0
                    (refIdx tx txOrderRef)
                    none
                    (I 0)
                    0
                    (l1ForMkEv tx)
                ]
         in rewardCtxFor tx {redeemers = [(Spending ownRef, red)]} (I 0)

      -- ---- 3. Yield carriage via StructuredDataCarriage under 64-depth Branch MPF ----
      -- 3a. L2TransactionTransition (3 x 64-depth Branch MPF)
      inp0Item = inputItem (h32 0x7e) 1
      tf1 = mkTxFixture baseBody {bInputs = [inp0Item], bOutputs = [baseOutCbor]}
      leafL2 = Constr 0 [B tf1.tfTxId, Constr 0 [B tf1.tfCompactNormal, B tf1.tfWitnessSetCbor, B tf1.tfLengthsCbor]]
      l2ValBytes = serialise leafL2
      evKeyL2 = Constr 2 [B tf1.tfTxId]
      e2sValL2 = Constr 0 [I 0, Constr 2 []]
      prePhasL2 = mkSingleLeafPair inp0Item "old-utxo"
      stepL2 = mkStep 0 evKeyL2 2 prePhasL2 (h32 0xaa) 0 0
      nL2T = mkBranch64Neighbors 0x81
      nL2E = mkBranch64Neighbors 0x82
      nL2S = mkBranch64Neighbors 0x83
      tPhasL2 = mkBranch64Root (serialise (I 0)) (serialise stepL2) nL2T
      tRootL2 = countedRoot 4 tPhasL2 1
      e2sPhasL2 = mkBranch64Root (serialise evKeyL2) (serialise e2sValL2) nL2E
      e2sRootL2 = countedRoot 5 e2sPhasL2 1
      l2Phas = mkBranch64Root tf1.tfTxId l2ValBytes nL2S
      l2Root = countedRoot 2 l2Phas 1
      hdrL2 = mkHeader defaultHdrCfg {hcPrevUtxos = prePhasL2, hcTxsRoot = l2Root, hcTraceRoot = tRootL2, hcE2sRoot = e2sRootL2, hcL2Cnt = 1}
      hHashL2 = blake224 (serialise hdrL2)
      commitL2 = yieldStructCommitM hHashL2 hdrL2 4 stepL2 (B tf1.tfTxId) l2ValBytes Nothing
      rL2Env = refAt 0xd8 0
      rL2TH = refAt 0xd8 1
      rL2TP = refAt 0xd8 2
      rL2EH = refAt 0xd8 3
      rL2EP = refAt 0xd8 4
      rL2SH = refAt 0xd8 5
      rL2SP = refAt 0xd8 6
      l2Refs =
        [ dataRefIn rL2Env (List [B hHashL2, hdrL2])
        , dataRefIn rL2TH (List [Constr 4 [], B tRootL2, B tPhasL2, I 1, I 0, stepL2])
        , dataRefIn rL2TP (List (mkBranch64Steps nL2T))
        , dataRefIn rL2EH (List [Constr 5 [], B e2sRootL2, B e2sPhasL2, I 1, evKeyL2, e2sValL2])
        , dataRefIn rL2EP (List (mkBranch64Steps nL2E))
        , dataRefIn rL2SH (List [Constr 2 [], B l2Root, B l2Phas, I 1, B tf1.tfTxId, B l2ValBytes])
        , dataRefIn rL2SP (List (mkBranch64Steps nL2S))
        ]
      l2MkEv tx =
        let idx = refIdx tx
            tpT = mkTailProofTree 0 idx rL2TH [rL2TP]
            e2T = mkTailProofTree 0 idx rL2EH [rL2EP]
            smT = mkTailProofTree 0 idx rL2SH [rL2SP]
            faultT = sdcConstr 4 (sdcListItems [sdcConstr 4 (sdcListItems [tpT, e2T, smT])])
         in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx rL2Env), sdcListItems [faultT]]))
      stL2_6 = initialStateStructuredD 0 commitL2
      stL2_0 = updateStateD stL2_6 [(1, I 0)]
      inFieldBytes = tf1.tfFields !! 0
      inTotal = toInteger (BS.length inFieldBytes)
      inStartHash = walkDigest (walkCheckpoint tf1.tfTxId 0 inTotal 1 0 1)
      stL2_1 = updateStateD stL2_0 [(1, I 1), (3, B tf1.tfTxId), (4, B inStartHash), (9, B prePhasL2)]
      stL2_5 = updateStateD stL2_1 [(1, I 5), (9, B (h32 0xbb))]
      l2RouteCtx =
        let nm = threadNameForHdr hdrL2
            tx =
              emptyTx
                { inputs = [threadInAt ownHash nm (stepDatum none)]
                , referenceInputs = l2Refs
                , outputs = [threadOutAt (finalHashes !! 4) nm (stepDatum (some stL2_6))]
                , signatories = [prover]
                }
            red = Constr 1 [Constr 1 [I (inputAt tx), I 0, l2MkEv tx]]
         in spendingContext tx {redeemers = [(Spending ownRef, red)]} ownRef
      mkL2Ph6Ctx stIn stOut =
        let nm = threadNameForHdr hdrL2
            tx =
              emptyTx
                { inputs = [threadInAt ownHash nm (stepDatum (some stIn))]
                , referenceInputs = l2Refs
                , outputs = [threadOutAt ownHash nm (stepDatum (some stOut))]
                , signatories = [prover]
                }
            red = Constr 1 [mkYieldArgsCarrierD (inputAt tx) 0 0 0 [] (l2MkEv tx) [] 0 none none none]
         in spendingContext tx {redeemers = [(Spending ownRef, red)]} ownRef
      l2OpenCtx = rewardCtxFor (mkDispYieldCarrierTx stL2_0 stL2_1 l2Refs l2MkEv [] none) (Constr 0 [B inFieldBytes])
      l2Replay5Ctx = rewardCtxFor (mkDispYieldCarrierTx stL2_5 stL2_5 l2Refs l2MkEv [] none) (I 0)
      l2Replay5BadCtx =
        let stBad = updateStateD stL2_5 [(2, Constr 1 [B (h32 0xff)])]
         in rewardCtxFor (mkDispYieldCarrierTx stBad stBad l2Refs l2MkEv [] none) (I 0)

      -- 3b. ValidDepositTransition (4 x 64-depth Branch MPF including 64-depth InsertWitness)
      evKeyDep = Constr 3 [depIdAuth]
      e2sValDep = Constr 0 [I 0, Constr 3 []]
      depProjKey = outrefKey (h32 0x7a) 3
      depInfoBytes = serialise depInfoAuth
      nDepT = mkBranch64Neighbors 0x91
      nDepE = mkBranch64Neighbors 0x92
      nDepS = mkBranch64Neighbors 0x93
      nDepP = mkBranch64Neighbors 0x94
      (depPreRoot, depPostRoot) = mkBranch64InsertRoots depProjKey baseOutDescAt3 nDepP
      stepDep = mkStep 0 evKeyDep 3 depPreRoot (h32 0xaa) 0 0
      tPhasDep = mkBranch64Root (serialise (I 0)) (serialise stepDep) nDepT
      tRootDep = countedRoot 4 tPhasDep 1
      e2sPhasDep = mkBranch64Root (serialise evKeyDep) (serialise e2sValDep) nDepE
      e2sRootDep = countedRoot 5 e2sPhasDep 1
      dPhasDep = mkBranch64Root (serialise depIdAuth) depInfoBytes nDepS
      dRootDep = countedRoot 3 dPhasDep 1
      hdrDep = mkHeader defaultHdrCfg {hcPrevUtxos = depPreRoot, hcDepRoot = dRootDep, hcTraceRoot = tRootDep, hcE2sRoot = e2sRootDep, hcDepCnt = 1}
      hHashDep = blake224 (serialise hdrDep)
      commitDep = yieldStructCommitM hHashDep hdrDep 3 stepDep depIdAuth depInfoBytes (Just (B depProjKey, baseOutDescAt3))
      rDepEnv = refAt 0xd9 0
      rDepTH = refAt 0xd9 1
      rDepTP = refAt 0xd9 2
      rDepEH = refAt 0xd9 3
      rDepEP = refAt 0xd9 4
      rDepSH = refAt 0xd9 5
      rDepSP = refAt 0xd9 6
      rDepPH = refAt 0xd9 7
      rDepPP = refAt 0xd9 8
      mkDepRefs projValBytes =
        [ dataRefIn rDepEnv (List [B hHashDep, hdrDep])
        , dataRefIn rDepTH (List [Constr 4 [], B tRootDep, B tPhasDep, I 1, I 0, stepDep])
        , dataRefIn rDepTP (List (mkBranch64Steps nDepT))
        , dataRefIn rDepEH (List [Constr 5 [], B e2sRootDep, B e2sPhasDep, I 1, evKeyDep, e2sValDep])
        , dataRefIn rDepEP (List (mkBranch64Steps nDepE))
        , dataRefIn rDepSH (List [Constr 3 [], B dRootDep, B dPhasDep, I 1, depIdAuth, B depInfoBytes])
        , dataRefIn rDepSP (List (mkBranch64Steps nDepS))
        , dataRefIn rDepPH (List [B depProjKey, B projValBytes])
        , dataRefIn rDepPP (List (mkBranch64Steps nDepP))
        ]
      depRefs = mkDepRefs baseOutDescAt3
      depRefsBadProj = mkDepRefs baseOutDesc
      depMkEv tx =
        let idx = refIdx tx
            tpT = mkTailProofTree 0 idx rDepTH [rDepTP]
            e2T = mkTailProofTree 0 idx rDepEH [rDepEP]
            smT = mkTailProofTree 0 idx rDepSH [rDepSP]
            prT = mkTailProofTree 0 idx rDepPH [rDepPP]
            faultT = sdcConstr 4 (sdcListItems [sdcConstr 3 (sdcListItems [tpT, e2T, smT, prT])])
         in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx rDepEnv), sdcListItems [faultT]]))
      stDep_6 = initialStateStructuredD 1 commitDep
      stDep_0 = updateStateD stDep_6 [(1, I 0)]
      outHashDep = blake256 baseOutCbor
      stDep_2 =
        updateStateD
          stDep_0
          [ (1, I 2)
          , (6, I 1)
          , (7, B outHashDep)
          , (9, B depPreRoot)
          , (17, I 3)
          , (18, B (serialise depComm))
          , (19, I 0)
          ]
      stDep_9 =
        updateStateD
          stDep_6
          [ (1, I 9)
          , (6, I 1)
          , (7, B outHashDep)
          , (8, I 0)
          , (9, B depPreRoot)
          , (16, B baseOutDescAt3)
          , (17, I 3)
          ]
      stDep_4 = updateStateD stDep_9 [(1, I 4)]
      stDep_5 =
        updateStateD
          stDep_4
          [ (1, I 5)
          , (7, B "")
          , (8, I 1)
          , (9, B depPostRoot)
          , (10, Constr 0 [List []])
          , (11, B "")
          , (12, B "")
          , (13, I 0)
          , (14, I 0)
          , (15, none)
          , (16, B "")
          ]
      depRouteCtx =
        let nm = threadNameForHdr hdrDep
            tx =
              emptyTx
                { inputs = [threadInAt ownHash nm (stepDatum none)]
                , referenceInputs = depRefs
                , outputs = [threadOutAt (finalHashes !! 5) nm (stepDatum (some stDep_6))]
                , signatories = [prover]
                }
            red = Constr 1 [Constr 1 [I (inputAt tx), I 0, depMkEv tx]]
         in spendingContext tx {redeemers = [(Spending ownRef, red)]} ownRef
      depPh6Ctx =
        let nm = threadNameForHdr hdrDep
            tx =
              emptyTx
                { inputs = [threadInAt ownHash nm (stepDatum (some stDep_6))]
                , referenceInputs = depRefs
                , outputs = [threadOutAt ownHash nm (stepDatum (some stDep_0))]
                , signatories = [prover]
                }
            red = Constr 1 [mkYieldArgsCarrierD (inputAt tx) 0 0 0 [] (depMkEv tx) [] 0 none none none]
         in spendingContext tx {redeemers = [(Spending ownRef, red)]} ownRef
      depProj0Ctx =
        let nm = threadNameForHdr hdrDep
            tx =
              emptyTx
                { inputs = [threadInAt dispatcherHash nm (stepDatum (some stDep_0))]
                , referenceInputs = [hubRefIn, depOrderIn] <> depRefs
                , outputs = [threadOutAt dispatcherHash nm (stepDatum (some stDep_2))]
                , validRange = closedRange (hdrEnd + 100) (hdrEnd + 500)
                }
            args = mkYieldArgsCarrierD 0 0 (refIdx tx hubRef) 0 [] (depMkEv tx) [] (refIdx tx histRef) none none none
         in rewardCtxFor tx {redeemers = [(Spending ownRef, Constr 1 [args])]} (B outHashDep)
      depReplay9Ctx = rewardCtxFor (mkDispYieldCarrierTx stDep_9 stDep_4 depRefs depMkEv [] none) (I 0)
      depReplay9BadCtx = rewardCtxFor (mkDispYieldCarrierTx stDep_9 stDep_4 depRefsBadProj depMkEv [] none) (I 0)
      depReplay4Ctx = rewardCtxFor (mkDispYieldCarrierTx stDep_4 stDep_5 depRefs depMkEv [] none) (I 0)
      depReplay5Ctx = rewardCtxFor (mkDispYieldCarrierTx stDep_5 stDep_5 depRefs depMkEv [] none) (I 0)
   in testGroup
        "StructuredDataCarriage & 64-depth Branch MPF (P0-5/P0-6)"
        [ testCase "4x64-depth ValidWithdrawalTransition flat CBOR > 33 KB while StructuredDataCarriage redeemer < 2 KB" $ do
            assertBool "flat 4x64-depth proof exceeds 33 KB" (BS.length (serialise wdFullFlat) > 33_000)
            assertBool "route_v1 Arm 1 redeemer stays < 2 KB" (BS.length (serialise wdRouteRed) < 2_000)
        , testCase "route_v1 Arm 1 routes 4x64-depth ValidWithdrawalTransition (< 8B CPU, < 12M MEM)" $
            assertAcceptBudget "fraud_proofs/transition_trace/route_v1.main.spend" routeParams wdRouteCtx maxCpu maxMem
        , testCase "withdrawal_v1 verifies 4x64-depth Branch MPF via StructuredDataCarriage (< 8B CPU, < 12M MEM)" $
            assertAcceptBudget
              "fraud_proofs/transition_trace/withdrawal_v1.main.spend"
              directParams
              (directCarriedSpendCtx hdrWd wdRefsSingle wdMkEvSingle)
              maxCpu
              maxMem
        , testCase "withdrawal_v1 verifies 4x64-depth Branch MPF via 2x32-step ListParts chunks (< 8B CPU, < 12M MEM)" $
            assertAcceptBudget
              "fraud_proofs/transition_trace/withdrawal_v1.main.spend"
              directParams
              (directCarriedSpendCtx hdrWd wdRefsSplit wdMkEvSplit)
              maxCpu
              maxMem
        , testCase "withdrawal_v1 rejects 4x64-depth ValidWithdrawalTransition when post_root matches" $
            assertRejectScript
              "fraud_proofs/transition_trace/withdrawal_v1.main.spend"
              directParams
              (directCarriedSpendCtx hdrWdMatch wdRefsMatch wdMkEvMatch)
        , testCase "withdrawal_v1 rejects carried proof with mismatched header hash in datum" $
            assertRejectScript
              "fraud_proofs/transition_trace/withdrawal_v1.main.spend"
              directParams
              wdBadHashCtx
        , testCase "control_v1 verifies 2x64-depth TraceLinkFault via StructuredDataCarriage (< 8B CPU, < 12M MEM)" $
            assertAcceptBudget
              "fraud_proofs/transition_trace/control_v1.main.spend"
              directParams
              (directCarriedSpendCtx hdrCtrl ctrlRefs ctrlMkEv)
              maxCpu
              maxMem
        , testCase "source_v1 verifies 2x64-depth SourcePhaseMismatch via StructuredDataCarriage (< 8B CPU, < 12M MEM)" $
            assertAcceptBudget
              "fraud_proofs/transition_trace/source_v1.main.spend"
              directParams
              (directCarriedSpendCtx hdrSrc srcRefs srcMkEv)
              maxCpu
              maxMem
        , testCase "forced_v1 verifies 3x64-depth InvalidForcedTransactionNoOpTransition via StructuredDataCarriage (< 8B CPU, < 12M MEM)" $
            assertAcceptBudget
              "fraud_proofs/transition_trace/forced_v1.main.spend"
              directParams
              (directCarriedSpendCtx hdrFor forRefs forMkEv)
              maxCpu
              maxMem
        , testCase "duplicate_v1 verifies 2x64-depth DuplicateTraceEvent via StructuredDataCarriage (< 8B CPU, < 12M MEM)" $
            assertAcceptBudget
              "fraud_proofs/transition_trace/duplicate_v1.main.spend"
              directParams
              (directCarriedSpendCtx hdrDup dupRefs dupMkEv)
              maxCpu
              maxMem
        , testCase "l1_event_v1 + l1_event_yield.timing verify 64-depth OmittedDueDeposit via StructuredDataCarriage (< 8B CPU, < 12M MEM)" $ do
            assertAcceptBudget "fraud_proofs/transition_trace/l1_event_v1.main.spend" l1EvV1Params l1DepV1Ctx maxCpu maxMem
            assertAcceptBudget "fraud_proofs/transition_trace/l1_event_yield.timing.withdraw" timingParams (mkL1TimingCarriedCtx 0) maxCpu maxMem
        , testCase "l1_event_yield.timing rejects carried proof with mismatched wTag in datum" $
            assertRejectScript "fraud_proofs/transition_trace/l1_event_yield.timing.withdraw" timingParams (mkL1TimingCarriedCtx 1)
        , testCase "l1_event_v1 + l1_event_yield.forced_timing verify 64-depth OutOfWindowForcedTransaction via StructuredDataCarriage (< 8B CPU, < 12M MEM)" $ do
            assertAcceptBudget "fraud_proofs/transition_trace/l1_event_v1.main.spend" l1EvV1Params l1ForV1Ctx maxCpu maxMem
            assertAcceptBudget "fraud_proofs/transition_trace/l1_event_yield.forced_timing.withdraw" forcedTimingParams l1ForTimingCtx maxCpu maxMem
        , testCase "L2 yield pipeline (3x64-depth Branch MPF) via StructuredDataCarriage: route -> phase 6 -> l2_open -> l2_replay (< 8B CPU, < 12M MEM)" $ do
            assertAcceptBudget "fraud_proofs/transition_trace/route_v1.main.spend" routeParams l2RouteCtx maxCpu maxMem
            assertAcceptBudget "fraud_proofs/transition_trace/accepted_transaction_v1.main.spend" accTxParams (mkL2Ph6Ctx stL2_6 stL2_0) maxCpu maxMem
            assertAcceptBudget "fraud_proofs/transition_trace/accepted_transaction_yields.l2_open.withdraw" l2CertParams l2OpenCtx maxCpu maxMem
            assertAcceptBudget "fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay.withdraw" dispParam l2Replay5Ctx maxCpu maxMem
        , testCase "L2 yield pipeline rejects tampered StructuredDataCarriage commitment at phase 6 and l2_replay" $ do
            let stBad6 = initialStateStructuredD 0 (h32 0xff)
                stBad0 = updateStateD stBad6 [(1, I 0)]
            assertRejectScript "fraud_proofs/transition_trace/accepted_transaction_v1.main.spend" accTxParams (mkL2Ph6Ctx stBad6 stBad0)
            assertRejectScript "fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay.withdraw" dispParam l2Replay5BadCtx
        , testCase "Deposit yield pipeline (4x64-depth Branch MPF incl. InsertWitness) via StructuredDataCarriage (< 8B CPU, < 12M MEM)" $ do
            assertAcceptBudget "fraud_proofs/transition_trace/route_v1.main.spend" routeParams depRouteCtx maxCpu maxMem
            assertAcceptBudget "fraud_proofs/transition_trace/deposit_v1.main.spend" depV1Params depPh6Ctx maxCpu maxMem
            assertAcceptBudget "fraud_proofs/transition_trace/deposit_yields.projection.withdraw" depProjParams depProj0Ctx maxCpu maxMem
            assertAcceptBudget "fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay.withdraw" dispParam depReplay9Ctx maxCpu maxMem
            assertAcceptBudget "fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay.withdraw" dispParam depReplay4Ctx maxCpu maxMem
            assertAcceptBudget "fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay.withdraw" dispParam depReplay5Ctx maxCpu maxMem
        , testCase "Deposit yield pipeline rejects tampered projection value in StructuredDataCarriage at phase 9" $
            assertRejectScript "fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay.withdraw" dispParam depReplay9BadCtx
        ]

-- Top-level suite (all 25 validators / 50 handlers) ---------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "transition_trace (25 validators / 50 handlers)"
    ( [ controlTests ledger
      , duplicateTests ledger
      , sourceTests ledger
      , withdrawalTests ledger
      , forcedTests ledger
      , routeTests ledger
      , accTxV1Tests ledger
      , depositV1Tests ledger
      , l1EventV1Tests ledger
      ]
        <> l1EventYieldTests ledger
        <> outputPipelineYieldTests ledger
        <> acceptedTxYieldTests ledger
        <> [structuredCarriageDepth64Tests]
    )
