{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for all 11 validation-trace case/thread/bond/config/
expiry/timeout/award/dispute/source/boundary/game/proof_item validators
(P081 + P082, 23 blueprint handler titles) against the Aiken build.
-}
module Validators.FaultProofs.ValidationTraceCase (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Kernels.ValidationTraceCaseModel
import Midgard.Env (preprodTesting)
import Midgard.Env qualified as Env
import Midgard.FaultProof.ValidationTrace.Case (
  configAssetName,
  hubOracleAssetName,
 )
import Midgard.FaultProof.ValidationTrace.Case qualified as VtCase
import Midgard.FaultProof.ValidationTrace.Core (
  phaseCanonicalDecode,
  phaseCek,
  phaseTerminal,
  turnAwaitingChallenger,
  turnReadyForOneStep,
  verdictAccepted,
  verdictPending,
  verdictRejected,
  winnerChallengerWins,
  winnerDefenderWins,
  winnerNeitherClaimValid,
 )
import Midgard.FaultProof.ValidationTrace.Core qualified as VtCore
import Midgard.Lib.TransitionTrace (eventToStepRootDomain, transactionsV1RootDomain, transitionTraceRootDomain)
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.ProtocolParams (policyParam, withParams)
import Validators.FaultProofs.SubjectFixture (protocolPolicy, protocolRef)
import Validators.FaultProofs.StepCases (inline, none, purposeCases, refAt, some)

-- Shared protocol hashes & tx helpers -----------------------------------------

caseFloorLovelace, fraudProofOutputLovelace, threadFloorLovelace, disputeSideClockMilliseconds, maxDisputeDurationMilliseconds :: Integer
caseFloorLovelace = VtCase.caseFloorLovelace preprodTesting
fraudProofOutputLovelace = Env.fraudProofOutputLovelace preprodTesting
threadFloorLovelace = VtCase.threadFloorLovelace preprodTesting
disputeSideClockMilliseconds = Env.disputeSideClockMilliseconds preprodTesting
maxDisputeDurationMilliseconds = VtCore.maxDisputeDurationMilliseconds preprodTesting

cs :: ByteString -> CurrencySymbol
cs = CurrencySymbol . toBuiltin

tn :: ByteString -> TokenName
tn = TokenName . toBuiltin

sh :: ByteString -> ScriptHash
sh = ScriptHash . toBuiltin

pkh :: ByteString -> PubKeyHash
pkh = PubKeyHash . toBuiltin

scrAddr :: ByteString -> Address
scrAddr h = Address (ScriptCredential (sh h)) Nothing

keyAddr :: ByteString -> Address
keyAddr h = Address (PubKeyCredential (pkh h)) Nothing

treasuryAddr :: Address
treasuryAddr = scrAddr goldenTreasuryScriptHash

-- Fixed distinct 28-byte hashes (ordered intentionally)
casePolicyH, threadPolicyH, hubPolicyH, configPolicyH, fpPolicyH, fpAddrH :: ByteString
casePolicyH = h28 0x20
threadPolicyH = h28 0x30
hubPolicyH = h28 0x40
configPolicyH = h28 0x41
fpPolicyH = h28 0x50
fpAddrH = h28 0x51

sourceV1H, gameV1H, boundaryV1H, awardV1H, timeoutV1H, bondV1H, expiryV1H :: ByteString
sourceV1H = h28 0x60
gameV1H = h28 0x61
boundaryV1H = h28 0x62
awardV1H = h28 0x63
timeoutV1H = h28 0x64
bondV1H = h28 0x65
expiryV1H = h28 0x66

activeOpsH, retiredOpsH, sqPolicyH, disputeV1H :: ByteString
activeOpsH = h28 0x70
retiredOpsH = h28 0x71
sqPolicyH = h28 0x72
disputeV1H = h28 0x73

proverH, defenderH, defender2H :: ByteString
proverH = h28 0x81
defenderH = h28 0x82
defender2H = h28 0x83

bondLovelace :: Integer
bondLovelace = 50_000_000

caseConfigHashes :: [ByteString]
caseConfigHashes = [sourceV1H, gameV1H, boundaryV1H, awardV1H, timeoutV1H, bondV1H, expiryV1H]

configRef :: TxInInfo
configRef =
  TxInInfo
    (refAt 0x90 0)
    ( TxOut
        (scrAddr configPolicyH)
        (value 2_000_000 [(cs configPolicyH, tn configAssetName, 1)])
        (inline (caseConfigD caseConfigHashes))
        Nothing
    )

fullHubDatumD :: Data
fullHubDatumD =
  let dummyP = B (h28 0xee)
      dummyA = addrScriptD (h28 0xef)
   in Constr
        0
        [ dummyP -- 0: registered_operators
        , B activeOpsH -- 1: active_operators
        , B retiredOpsH -- 2: retired_operators
        , dummyP -- 3: scheduler
        , B sqPolicyH -- 4: state_queue
        , dummyP -- 5: fraud_proof_catalogue
        , B fpPolicyH -- 6: fraud_proof
        , dummyP -- 7: deposit
        , dummyP -- 8: withdrawal
        , dummyP -- 9: tx_order
        , dummyA -- 10..15
        , dummyA
        , dummyA
        , dummyA
        , dummyA
        , dummyA
        , addrScriptD fpAddrH -- 16: fraud_proof_addr
        , dummyA -- 17..23
        , dummyA
        , dummyA
        , dummyA
        , dummyP
        , dummyP
        , dummyA
        ]

hubRefIn :: TxInInfo
hubRefIn =
  TxInInfo
    (refAt 0x91 0)
    ( TxOut
        (scrAddr hubPolicyH)
        (value 2_000_000 [(cs hubPolicyH, tn hubOracleAssetName, 1)])
        (inline fullHubDatumD)
        Nothing
    )

closedRange :: Integer -> Integer -> POSIXTimeRange
closedRange lo hi =
  Interval
    (LowerBound (Finite (POSIXTime lo)) True)
    (UpperBound (Finite (POSIXTime hi)) True)

fromLower :: Integer -> POSIXTimeRange
fromLower lo =
  Interval
    (LowerBound (Finite (POSIXTime lo)) True)
    (UpperBound PosInf True)

inIdxOf :: Tx -> TxOutRef -> Integer
inIdxOf tx r =
  toInteger . fromMaybe (error "inIdxOf: not found") $
    elemIndex r (txInInfoOutRef <$> txInfoInputs (txInfo tx))

refIdxOf :: Tx -> TxOutRef -> Integer
refIdxOf tx r =
  toInteger . fromMaybe (error "refIdxOf: not found") $
    elemIndex r (txInInfoOutRef <$> txInfoReferenceInputs (txInfo tx))

redIdxOf :: Tx -> ScriptPurpose -> Integer
redIdxOf tx p =
  toInteger . fromMaybe (error "redIdxOf: not found") $
    elemIndex p (fst <$> AssocMap.toList (txInfoRedeemers (txInfo tx)))

stepDatumD :: ByteString -> Data -> Data
stepDatumD prover stOpt = Constr 0 [B prover, stOpt]

stepDatum3D :: ByteString -> Data -> Integer -> ByteString -> ByteString -> Data
stepDatum3D prover stOpt startedAt defVkh expHash =
  Constr 0 [B prover, stOpt, Constr 0 [I startedAt, B defVkh, B expHash]]

spendCase :: [Data] -> String -> Expect -> TxOutRef -> Tx -> Data -> Case
spendCase params label expect oref tx red =
  Case
    { name = label
    , params
    , scriptContext = spendingContext tx {redeemers = (Spending oref, red) : tx.redeemers} oref
    , expect
    }

mintCase :: [Data] -> String -> Expect -> ByteString -> Tx -> Data -> Case
mintCase params label expect pol tx red =
  Case
    { name = label
    , params
    , scriptContext = mintingContext tx {redeemers = (Minting (cs pol), red) : tx.redeemers} (cs pol)
    , expect
    }

withdrawCase :: [Data] -> String -> Expect -> ByteString -> Tx -> Data -> Case
withdrawCase params label expect scr tx red =
  Case
    { name = label
    , params
    , scriptContext = rewardingContext tx {redeemers = (Rewarding (ScriptCredential (sh scr)), red) : tx.redeemers} (ScriptCredential (sh scr))
    , expect
    }

mintOnlyElseCases :: [Data] -> [Case]
mintOnlyElseCases params =
  let oref = refAt 0x10 0
      cred = ScriptCredential (sh casePolicyH)
      tx =
        emptyTx
          { inputs = [TxInInfo oref (TxOut (scrAddr casePolicyH) (adaValue 2_000_000) (inline (I 0)) Nothing)]
          , withdrawals = [(cred, 0)]
          , redeemers = [(Spending oref, I 0), (Rewarding cred, I 0)]
          }
   in [ Case "spend refused" params (spendingContext tx oref) Reject
      , Case "reward refused" params (rewardingContext tx cred) Reject
      ]

withdrawOnlyElseCases :: [Data] -> [Case]
withdrawOnlyElseCases params =
  let oref = refAt 0x10 0
      pol = cs expiryV1H
      tx =
        emptyTx
          { inputs = [TxInInfo oref (TxOut (scrAddr expiryV1H) (adaValue 2_000_000) (inline (I 0)) Nothing)]
          , mint = [(pol, tn "x", 1)]
          , redeemers = [(Spending oref, I 0), (Minting pol, I 0)]
          }
   in [ Case "spend refused" params (spendingContext tx oref) Reject
      , Case "mint refused" params (mintingContext tx pol) Reject
      ]

mintAndSpendElseCases :: [Data] -> [Case]
mintAndSpendElseCases params =
  let cred = ScriptCredential (sh casePolicyH)
      tx = emptyTx {withdrawals = [(cred, 0)], redeemers = [(Rewarding cred, I 0)]}
   in [Case "reward refused" params (rewardingContext tx cred) Reject]

-- Shared golden claim & trace fixtures ----------------------------------------

-- | Multi-redeemer normal L2 tx (satisfies R-DESC source_requires_trace!).
mkClaimFixture :: (HeaderSpec, Data, Data, ByteString, Data, MachineStateSpec, MachineStateSpec, ByteString, Data, ByteString, ByteString)
mkClaimFixture =
  let ek = eventKeyL2 multiRedeemerTxId
      tsStep = transitionStepD 1 0 ek 2 goldenMultiRedeemerA_PreRoot (h32 0xaa)
      tsKey = I 0
      tsPhasRoot = mpfRoot1 (serialiseDataBS tsKey) (serialiseDataBS tsStep)
      tsCounted = commitCountedRootModel transitionTraceRootDomain tsPhasRoot 1
      etsVal = eventToStepValD 0 2
      etsPhasRoot = mpfRoot1 (serialiseDataBS ek) (serialiseDataBS etsVal)
      etsCounted = commitCountedRootModel eventToStepRootDomain etsPhasRoot 1
      srcVal = l2TxSourceD multiRedeemerTxId multiRedeemerCompact multiRedeemerWitnessSet multiRedeemerLengths
      txPhasRoot = mpfRoot1 multiRedeemerTxId (serialiseDataBS srcVal)
      txCounted = commitCountedRootModel transactionsV1RootDomain txPhasRoot 1
      hdrSpec =
        headerSpecA
          { hdrExpectedNetworkId = 0
          , hdrTxsRoot = txCounted
          , hdrL2Count = 1
          , hdrTraceRoot = tsCounted
          , hdrEtsRoot = etsCounted
          }
      hdrD = headerD hdrSpec
      hdrHash = BS.take 28 (blake2b256 (serialiseDataBS hdrD))
      tsm = rootMembershipD transitionTraceRootDomain tsCounted tsPhasRoot 1 tsKey tsStep []
      ets = rootMembershipD eventToStepRootDomain etsCounted etsPhasRoot 1 ek etsVal []
      srcMem = normalValidationSourceD (rootMembershipD transactionsV1RootDomain txCounted txPhasRoot 1 (B multiRedeemerTxId) srcVal [])
      claimD = claimWitnessD 1 tsm ets srcMem
      initSpec =
        deriveInitialStateModel
          hdrSpec
          ek
          False
          multiRedeemerTxId
          multiRedeemerCompact
          multiRedeemerWitnessSet
          multiRedeemerLengths
          goldenMultiRedeemerA_PreRoot
      termRejSpec =
        initSpec
          { msPhase = phaseTerminal
          , msProgramCounter = 0
          , msVerdict = verdictRejected
          , msRejectionCodeHash = h32 0xdd
          }
      initHash = hashMachineStateModel initSpec
      termHash = hashMachineStateModel termRejSpec
      chStates = [initHash, h32 0x11, h32 0x22, h32 0x33, termHash]
      chRoot = buildTraceRoot chStates
      chTermProof = buildTraceProof chStates 4
   in (hdrSpec, hdrD, ek, hdrHash, claimD, initSpec, termRejSpec, chRoot, chTermProof, initHash, termHash)

-- 1. proof_item_v1.main -------------------------------------------------------

proofItemCases :: [Case]
proofItemCases =
  let oref = refAt 0x01 0
      pol = cs (h28 0x99)
      cred = ScriptCredential (sh (h28 0x99))
      tx =
        emptyTx
          { inputs = [TxInInfo oref (TxOut (scrAddr (h28 0x99)) (adaValue 2_000_000) (inline (I 0)) Nothing)]
          , mint = [(pol, tn "a", 1)]
          , withdrawals = [(cred, 0)]
          , redeemers = [(Spending oref, I 0), (Minting pol, I 0), (Rewarding cred, I 0)]
          }
   in [ Case "spend fails" [] (spendingContext tx oref) Reject
      , Case "mint fails" [] (mintingContext tx pol) Reject
      , Case "reward fails" [] (rewardingContext tx cred) Reject
      ]

-- 2. dispute_bond_v1.main -----------------------------------------------------

disputeBondCases :: [Case]
disputeBondCases =
  let params = [B casePolicyH]
      caseRef = refAt 0x11 0
      bondRef = refAt 0x11 1
      cid = h32 0xaa
      bMarker = bondMarkerNameModel cid
      caseIn = TxInInfo caseRef (TxOut (scrAddr casePolicyH) (value 5_000_000 [(cs casePolicyH, tn cid, 1)]) NoOutputDatum Nothing)
      bondIn = TxInInfo bondRef (TxOut (scrAddr bondV1H) (value bondLovelace [(cs casePolicyH, tn bMarker, 1)]) (inline (bondDatumD (h28 0x01) proverH cid)) Nothing)
      baseTx =
        emptyTx
          { inputs = [caseIn, bondIn]
          , redeemers = [(Spending caseRef, caseCloseRedeemerD (inIdxOf (emptyTx {inputs = [caseIn, bondIn]}) bondRef) 0 1)]
          }
      cIdx = inIdxOf baseTx caseRef
      otherCaseIn = TxInInfo caseRef (TxOut (scrAddr casePolicyH) (value 5_000_000 [(cs casePolicyH, tn (h32 0xbb), 1)]) NoOutputDatum Nothing)
      noNftCaseIn = TxInInfo caseRef (TxOut (scrAddr casePolicyH) (adaValue 5_000_000) NoOutputDatum Nothing)
      shortCaseIn = TxInInfo caseRef (TxOut (scrAddr casePolicyH) (value 5_000_000 [(cs casePolicyH, tn "\x01\x02", 1)]) NoOutputDatum Nothing)
      bondRef2 = refAt 0x11 2
      otherMarkerBondIn = TxInInfo bondRef (TxOut (scrAddr bondV1H) (value bondLovelace [(cs casePolicyH, tn (bondMarkerNameModel (h32 0xbb)), 1)]) (inline (bondDatumD (h28 0x01) proverH cid)) Nothing)
      bondIn2 = TxInInfo bondRef2 (TxOut (scrAddr bondV1H) (value bondLovelace [(cs casePolicyH, tn bMarker, 1)]) (inline (bondDatumD (h28 0x01) proverH cid)) Nothing)
      twoBondTx =
        emptyTx
          { inputs = [caseIn, bondIn, bondIn2]
          , redeemers = [(Spending caseRef, caseCloseRedeemerD (inIdxOf (emptyTx {inputs = [caseIn, bondIn, bondIn2]}) bondRef) 0 1)]
          }
      wrongCidBondIn = TxInInfo bondRef (TxOut (scrAddr bondV1H) (value bondLovelace [(cs casePolicyH, tn bMarker, 1)]) (inline (bondDatumD (h28 0x01) proverH (h32 0xbb))) Nothing)
      noMarkerBondIn = TxInInfo bondRef (TxOut (scrAddr bondV1H) (adaValue bondLovelace) (inline (bondDatumD (h28 0x01) proverH cid)) Nothing)
      shortCidBondIn = TxInInfo bondRef (TxOut (scrAddr bondV1H) (value bondLovelace [(cs casePolicyH, tn bMarker, 1)]) (inline (bondDatumD (h28 0x01) proverH "\x01\x02")) Nothing)
      noDatumBondIn = TxInInfo bondRef (TxOut (scrAddr bondV1H) (value bondLovelace [(cs casePolicyH, tn bMarker, 1)]) NoOutputDatum Nothing)
   in [ spendCase params "valid bond settle with CaseClose" Accept bondRef baseTx (settleWithCaseD cIdx)
      , spendCase params "wrong case_id in bond datum refused" Reject bondRef baseTx {inputs = [caseIn, wrongCidBondIn]} (settleWithCaseD cIdx)
      , spendCase params "missing bond marker on bond input refused" Reject bondRef baseTx {inputs = [caseIn, noMarkerBondIn]} (settleWithCaseD cIdx)
      , spendCase params "bond with another case's marker refused" Reject bondRef baseTx {inputs = [caseIn, otherMarkerBondIn]} (settleWithCaseD cIdx)
      , spendCase params "CaseClose pointing at another valid bond refused" Reject bondRef2 twoBondTx (settleWithCaseD (inIdxOf twoBondTx caseRef))
      , spendCase params "case input holds another case NFT refused" Reject bondRef baseTx {inputs = [otherCaseIn, bondIn]} (settleWithCaseD cIdx)
      , spendCase params "case input holds no NFT refused" Reject bondRef baseTx {inputs = [noNftCaseIn, bondIn]} (settleWithCaseD cIdx)
      , spendCase params "non-CaseClose case redeemer refused" Reject bondRef baseTx {redeemers = [(Spending caseRef, threadCloseRedeemerD 0 1 0 defenderH)]} (settleWithCaseD cIdx)
      , spendCase params "missing case spend redeemer refused" Reject bondRef baseTx {redeemers = []} (settleWithCaseD cIdx)
      , spendCase params "wrong bond_input_index in CaseClose refused" Reject bondRef baseTx {redeemers = [(Spending caseRef, caseCloseRedeemerD cIdx 0 1)]} (settleWithCaseD cIdx)
      , spendCase params "out-of-bounds bond_input_index in CaseClose refused" Reject bondRef baseTx {redeemers = [(Spending caseRef, caseCloseRedeemerD 5 0 1)]} (settleWithCaseD cIdx)
      , spendCase params "negative case_input_index refused" Reject bondRef baseTx (settleWithCaseD (-1))
      , spendCase params "NoOutputDatum on bond input refused" Reject bondRef baseTx {inputs = [caseIn, noDatumBondIn]} (settleWithCaseD cIdx)
      , spendCase params "short case_id short-circuits to False when case NFT mismatches" Reject bondRef baseTx {inputs = [caseIn, shortCidBondIn]} (settleWithCaseD cIdx)
      , spendCase params "short case_id fails when reaching bond_marker_name" Reject bondRef baseTx {inputs = [shortCaseIn, shortCidBondIn]} (settleWithCaseD cIdx)
      ]

-- 3. thread_expiry_v1.main ----------------------------------------------------

threadExpiryCases :: [Case]
threadExpiryCases =
  let duration = maxDisputeDurationMilliseconds
      params = [B casePolicyH, I duration]
      thRef = refAt 0x12 0
      caseRef = refAt 0x12 1
      startedAt = 10_000
      cid = h32 0xac
      thName = threadTokenNameModel cid defenderH
      thSpec = openThreadSpec (openCaseSpec (h28 0x01) (eventKeyL2 (h32 0x02)) (h32 0x03) 4 (h32 0x04) proverH (h32 0x05) startedAt) cid defenderH (h32 0x06) (h32 0x07) startedAt startedAt
      thDatum3 = stepDatum3D proverH (some (threadD thSpec)) startedAt defenderH expiryV1H
      thIn = TxInInfo thRef (TxOut (scrAddr gameV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline thDatum3) Nothing)
      refundOut = TxOut (keyAddr defenderH) (adaValue (threadFloorLovelace - 200_000)) (inline (toData thRef)) Nothing
      validTx =
        emptyTx
          { inputs = [thIn]
          , outputs = [refundOut]
          , fee = 200_000
          , mint = [(cs casePolicyH, tn thName, -1)]
          , withdrawals = [(ScriptCredential (sh expiryV1H), 0)]
          , validRange = fromLower (startedAt + duration + 1)
          }
      caseIn = TxInInfo caseRef (TxOut (scrAddr casePolicyH) (adaValue 5_000_000) NoOutputDatum Nothing)
      maxMoveFee = Env.maxDisputeMoveFeeLovelace preprodTesting
      extraWalletIn = TxInInfo (refAt 0x12 2) (TxOut (keyAddr proverH) (adaValue 2_000_000) NoOutputDatum Nothing)
      thName2 = threadTokenNameModel cid defender2H
      thIn2 = TxInInfo (refAt 0x12 3) (TxOut (scrAddr gameV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName2, 1)]) (inline thDatum3) Nothing)
      thInAwardStage = TxInInfo thRef (TxOut (scrAddr awardV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline (stepDatum3D proverH (some (Constr 0 [I 1])) startedAt defenderH expiryV1H)) Nothing)
      thInNoneState = TxInInfo thRef (TxOut (scrAddr gameV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline (stepDatum3D proverH none startedAt defenderH expiryV1H)) Nothing)
      thInLegacy2 = TxInInfo thRef (TxOut (scrAddr gameV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (threadD thSpec)))) Nothing)
      fullRefundOut = TxOut (keyAddr defenderH) (adaValue threadFloorLovelace) (inline (toData thRef)) Nothing
   in [ withdrawCase params "valid thread expiry (sole input pays fee)" Accept expiryV1H validTx (I 0)
      , withdrawCase params "valid thread expiry from non-game WinningResolution stage" Accept expiryV1H validTx {inputs = [thInAwardStage]} (I 0)
      , withdrawCase params "valid thread expiry with None inner state" Accept expiryV1H validTx {inputs = [thInNoneState]} (I 0)
      , withdrawCase params "multi-input expiry with full refund (zero fee allowance)" Accept expiryV1H validTx {inputs = [thIn, extraWalletIn], outputs = [fullRefundOut]} (I 0)
      , withdrawCase params "sole-input expiry fee capped at maxDisputeMoveFeeLovelace" Accept expiryV1H validTx {fee = maxMoveFee + 500_000, outputs = [TxOut (keyAddr defenderH) (adaValue (threadFloorLovelace - maxMoveFee)) (inline (toData thRef)) Nothing]} (I 0)
      , withdrawCase params "legacy 2-field StepDatum refused" Reject expiryV1H validTx {inputs = [thInLegacy2]} (I 0)
      , withdrawCase params "case input present in tx refused" Reject expiryV1H validTx {inputs = [thIn, caseIn]} (I 0)
      , withdrawCase params "multi-input expiry deducting fee refused" Reject expiryV1H validTx {inputs = [thIn, extraWalletIn]} (I 0)
      , withdrawCase params "sole-input expiry deducting above fee cap refused" Reject expiryV1H validTx {fee = maxMoveFee + 500_000, outputs = [TxOut (keyAddr defenderH) (adaValue (threadFloorLovelace - maxMoveFee - 1)) (inline (toData thRef)) Nothing]} (I 0)
      , withdrawCase params "two thread inputs in one tx refused" Reject expiryV1H validTx {inputs = [thIn, thIn2], outputs = [fullRefundOut]} (I 0)
      , withdrawCase params "before duration elapsed refused" Reject expiryV1H validTx {validRange = fromLower (startedAt + duration)} (I 0)
      , withdrawCase params "missing thread token burn refused" Reject expiryV1H validTx {mint = []} (I 0)
      , withdrawCase params "underpaid defender refund refused" Reject expiryV1H validTx {outputs = [TxOut (keyAddr defenderH) (adaValue (threadFloorLovelace - 200_001)) (inline (toData thRef)) Nothing]} (I 0)
      , withdrawCase params "refund to wrong payee refused" Reject expiryV1H validTx {outputs = [TxOut (keyAddr proverH) (adaValue threadFloorLovelace) (inline (toData thRef)) Nothing]} (I 0)
      , withdrawCase params "refund output missing datum refused" Reject expiryV1H validTx {outputs = [TxOut (keyAddr defenderH) (adaValue threadFloorLovelace) NoOutputDatum Nothing]} (I 0)
      , withdrawCase params "refund output with wrong datum refused" Reject expiryV1H validTx {outputs = [TxOut (keyAddr defenderH) (adaValue threadFloorLovelace) (inline (I 0)) Nothing]} (I 0)
      ]

-- 4. case_config_v1.main ------------------------------------------------------

caseConfigCases :: [Case]
caseConfigCases =
  let initRef = refAt 0x13 0
      params = [toData initRef]
      initIn = TxInInfo initRef (TxOut (keyAddr proverH) (adaValue 5_000_000) NoOutputDatum Nothing)
      cfgOut d = TxOut (scrAddr configPolicyH) (value 2_000_000 [(cs configPolicyH, tn configAssetName, 1)]) d Nothing
      validTx =
        emptyTx
          { inputs = [initIn]
          , outputs = [cfgOut (inline (caseConfigD caseConfigHashes))]
          , mint = [(cs configPolicyH, tn configAssetName, 1)]
          }
   in [ mintCase params "valid one-shot case config mint" Accept configPolicyH validTx (I 0)
      , mintCase params "missing init_utxo input refused" Reject configPolicyH validTx {inputs = []} (I 0)
      , mintCase params "wrong asset name refused" Reject configPolicyH validTx {mint = [(cs configPolicyH, tn "WRONG", 1)], outputs = [TxOut (scrAddr configPolicyH) (value 2_000_000 [(cs configPolicyH, tn "WRONG", 1)]) (inline (caseConfigD caseConfigHashes)) Nothing]} (I 0)
      , mintCase params "mint quantity 2 refused" Reject configPolicyH validTx {mint = [(cs configPolicyH, tn configAssetName, 2)]} (I 0)
      , mintCase params "config output at wrong address refused" Reject configPolicyH validTx {outputs = [TxOut (keyAddr proverH) (value 2_000_000 [(cs configPolicyH, tn configAssetName, 1)]) (inline (caseConfigD caseConfigHashes)) Nothing]} (I 0)
      , mintCase params "non-inline datum refused" Reject configPolicyH validTx {outputs = [cfgOut NoOutputDatum]} (I 0)
      , mintCase params "malformed CaseConfigV1 (6 fields) refused" Reject configPolicyH validTx {outputs = [cfgOut (inline (caseConfigD (take 6 caseConfigHashes)))]} (I 0)
      , mintCase params "malformed CaseConfigV1 (non-bytes field) refused" Reject configPolicyH validTx {outputs = [cfgOut (inline (Constr 0 (I 1 : (B <$> drop 1 caseConfigHashes))))]} (I 0)
      ]

-- 5. timeout_v1.main ----------------------------------------------------------

timeoutCases :: [Case]
timeoutCases =
  let params = [B casePolicyH, B expiryV1H]
      thRef = refAt 0x14 0
      caseRef = refAt 0x14 1
      startedAt = 10_000
      cid = h32 0xad
      thName = threadTokenNameModel cid defenderH
      cSpec = openCaseSpec (h28 0x01) (eventKeyL2 (h32 0x02)) (h32 0x03) 4 (h32 0x04) proverH (h32 0x05) startedAt
      thOpTurn = openThreadSpec cSpec cid defenderH (h32 0x06) (h32 0x07) startedAt startedAt
      thChTurn = thOpTurn {tsTurn = Constr turnAwaitingChallenger [I 2, B (h32 0x08)]}
      mkTx thSpec outcomeTag lowerTime =
        let thIn = TxInInfo thRef (TxOut (scrAddr timeoutV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (threadD thSpec)))) Nothing)
            cIn = TxInInfo caseRef (TxOut (scrAddr casePolicyH) (value 5_000_000 [(cs casePolicyH, tn cid, 1)]) NoOutputDatum Nothing)
            tx0 =
              emptyTx
                { inputs = [thIn, cIn]
                , mint = [(cs casePolicyH, tn thName, -1)]
                , validRange = fromLower lowerTime
                }
            tx = tx0 {redeemers = [(Spending caseRef, threadCloseRedeemerD 0 (inIdxOf tx0 thRef) outcomeTag defenderH)]}
         in (tx, Constr 0 [I (inIdxOf tx thRef), I (inIdxOf tx caseRef)])
      (opTx, opRed) = mkTx thOpTurn winnerChallengerWins (startedAt + disputeSideClockMilliseconds + 1)
      (chTx, chRed) = mkTx thChTurn winnerDefenderWins (startedAt + disputeSideClockMilliseconds + 1)
      (earlyTx, earlyRed) = mkTx thOpTurn winnerChallengerWins (startedAt + disputeSideClockMilliseconds)
      (wrongOutTx, wrongOutRed) = mkTx thOpTurn winnerDefenderWins (startedAt + disputeSideClockMilliseconds + 1)
      expiryTx =
        emptyTx
          { inputs = [TxInInfo thRef (TxOut (scrAddr timeoutV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) NoOutputDatum Nothing)]
          , withdrawals = [(ScriptCredential (sh expiryV1H), 0)]
          }
   in [ spendCase params "operator timeout closes as ChallengerWins" Accept thRef opTx opRed
      , spendCase params "challenger timeout closes as DefenderWins" Accept thRef chTx chRed
      , spendCase params "holder releases to expiry withdrawal" Accept thRef expiryTx (Constr 0 [I 0, I 0])
      , spendCase params "before clock expires refused" Reject thRef earlyTx earlyRed
      , spendCase params "outcome mismatch with case redeemer refused" Reject thRef wrongOutTx wrongOutRed
      , spendCase params "missing thread token burn refused" Reject thRef opTx {mint = []} opRed
      , spendCase params "ShapeOnly: extra field on CloseTimedOutThread" (ShapeOnly "only input_index and case_input_index are read") thRef opTx (Constr 0 [I (inIdxOf opTx thRef), I (inIdxOf opTx caseRef), I 9])
      ]

-- 6. boundary_v1.main ---------------------------------------------------------

boundaryCases :: [Case]
boundaryCases =
  let resolvers = [h28 (fromIntegral (0xa0 + i)) | i <- [0 :: Int .. 12]]
      params = [List (B <$> resolvers), B awardV1H, B casePolicyH, B expiryV1H]
      thRef = refAt 0x15 0
      siblingRef = refAt 0x15 1
      startedAt = 10_000
      cid = h32 0xae
      thName = threadTokenNameModel cid defenderH
      preSpec0 = defaultStateSpec phaseCanonicalDecode verdictPending
      preSpec11 = defaultStateSpec phaseCek verdictPending
      termSpec = (defaultStateSpec phaseTerminal verdictRejected) {msRejectionCodeHash = h32 0xdd}
      mkReadyThread preHash defHigh chHigh =
        let cSpec = openCaseSpec (h28 0x01) (eventKeyL2 (h32 0x02)) (h32 0x03) 4 chHigh proverH preHash startedAt
            t0 = openThreadSpec cSpec cid defenderH (h32 0x06) defHigh startedAt startedAt
         in t0 {tsLowIndex = 3, tsHighIndex = 4, tsAgreedLowHash = preHash, tsDefenderHighHash = defHigh, tsChallengerHighHash = chHigh, tsTurn = Constr turnReadyForOneStep []}
      th0 = mkReadyThread (hashMachineStateModel preSpec0) (h32 0x71) (h32 0x72)
      th11 = mkReadyThread (hashMachineStateModel preSpec11) (h32 0x71) (h32 0x72)
      -- Terminal fixed point: pre = termSpec, challenger high == preHash, defender high /= preHash -> ChallengerWins!
      thPad = mkReadyThread (hashMachineStateModel termSpec) (h32 0x71) (hashMachineStateModel termSpec)
      mkPrepTx thSpec preSpec targetH =
        let thIn = TxInInfo thRef (TxOut (scrAddr boundaryV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (threadD thSpec)))) Nothing)
            resSt = Constr 0 [I 1, machineStateD preSpec, B thSpec.tsDefenderHighHash, B thSpec.tsChallengerHighHash]
            out = TxOut (scrAddr targetH) (value (threadFloorLovelace - 200_000) [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some resSt))) Nothing
            tx = emptyTx {inputs = [thIn], outputs = [out], fee = 200_000, signatories = [pkh proverH]}
         in (tx, Constr 1 [Constr 0 [I (inIdxOf tx thRef), I 0, Constr 0 [machineStateD preSpec]]])
      (prep0Tx, prep0Red) = mkPrepTx th0 preSpec0 (resolvers !! 0)
      (prep11Tx, prep11Red) = mkPrepTx th11 preSpec11 (resolvers !! 11)
      (wrongResTx, wrongResRed) = mkPrepTx th0 preSpec0 (resolvers !! 1)
      padIn = TxInInfo thRef (TxOut (scrAddr boundaryV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (threadD thPad)))) Nothing)
      padOut = TxOut (scrAddr awardV1H) (value (threadFloorLovelace - 200_000) [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (Constr 0 [I 1])))) Nothing
      padTx = emptyTx {inputs = [padIn], outputs = [padOut], fee = 200_000, signatories = [pkh proverH]}
      padRed = Constr 1 [Constr 1 [I (inIdxOf padTx thRef), I 0, machineStateD termSpec]]
      expiryTx =
        emptyTx
          { inputs = [TxInInfo thRef (TxOut (scrAddr boundaryV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) NoOutputDatum Nothing)]
          , withdrawals = [(ScriptCredential (sh expiryV1H), 0)]
          }
      -- D2 sibling thread test (two inputs carrying same thread token name)
      siblingIn = TxInInfo siblingRef (TxOut (scrAddr gameV1H) (value 2_000_000 [(cs casePolicyH, tn thName, 1)]) NoOutputDatum Nothing)
      d2Tx = prep0Tx {inputs = prep0Tx.inputs <> [siblingIn], outputs = [TxOut (scrAddr (resolvers !! 0)) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (Constr 0 [I 1, machineStateD preSpec0, B th0.tsDefenderHighHash, B th0.tsChallengerHighHash])))) Nothing]}
   in [ spendCase params "PrepareResolution (phase 0 -> resolver 0)" Accept thRef prep0Tx prep0Red
      , spendCase params "PrepareResolution (phase 11 Cek -> resolver 11)" Accept thRef prep11Tx prep11Red
      , spendCase params "AwardTerminalPadding -> award_v1" Accept thRef padTx padRed
      , spendCase params "holder releases to expiry withdrawal" Accept thRef expiryTx (Constr 0 [I 0, I 0])
      , spendCase params "Cancel arm refused" Reject thRef prep0Tx (Constr 0 [I 0, I 0])
      , spendCase params "wrong resolver script hash refused" Reject thRef wrongResTx wrongResRed
      , spendCase params "missing prover signature refused" Reject thRef prep0Tx {signatories = []} prep0Red
      , spendCase params "D2: sibling input with same thread name refused" (AikenDefect "common.continue_validation_trace omits same-name sibling thread uniqueness") thRef d2Tx (Constr 1 [Constr 0 [I (inIdxOf d2Tx thRef), I 0, Constr 0 [machineStateD preSpec0]]])
      , spendCase params "ShapeOnly: PrepareResolution extra trailing field" (ShapeOnly "only input_index, output_index and evidence are read") thRef prep0Tx (Constr 1 [Constr 0 [I (inIdxOf prep0Tx thRef), I 0, Constr 0 [machineStateD preSpec0], I 9]])
      ]

-- 7. game_v1.main -------------------------------------------------------------

gameCases :: [Case]
gameCases =
  let params = [B boundaryV1H, B timeoutV1H, B casePolicyH, B expiryV1H]
      thRef = refAt 0x16 0
      siblingRef = refAt 0x16 1
      startedAt = 10_000
      cid = h32 0xaf
      thName = threadTokenNameModel cid defenderH
      defStates = [h32 0x10, h32 0x11, h32 0x12, h32 0x13, h32 0x14]
      chStatesAgree2 = [h32 0x10, h32 0x11, h32 0x12, h32 0x23, h32 0x24]
      chStatesDiff2 = [h32 0x10, h32 0x11, h32 0x22, h32 0x23, h32 0x24]
      defRoot = buildTraceRoot defStates
      chRootA = buildTraceRoot chStatesAgree2
      chRootD = buildTraceRoot chStatesDiff2
      mkOpen chRoot chHigh =
        let cSpec = openCaseSpec (h28 0x01) (eventKeyL2 (h32 0x02)) chRoot 4 chHigh proverH (h32 0x10) startedAt
         in openThreadSpec cSpec cid defenderH defRoot (h32 0x14) startedAt startedAt
      th0A = mkOpen chRootA (h32 0x24)
      th0D = mkOpen chRootD (h32 0x24)
      (lo1, hi1) = (startedAt + 1_000, startedAt + 2_000)
      thAfterDefA = revealDefenderMidpointModel th0A 2 (h32 0x12) lo1 hi1
      thAfterDefD = revealDefenderMidpointModel th0D 2 (h32 0x12) lo1 hi1
      (lo2, hi2) = (hi1 + 1_000, hi1 + 2_000)
      thAfterChAgree = revealChallengerMidpointModel thAfterDefA 2 (h32 0x12) (h32 0x12) lo2 hi2
      thAfterChDiff = revealChallengerMidpointModel thAfterDefD 2 (h32 0x12) (h32 0x22) lo2 hi2
      thReady = th0A {tsLowIndex = 2, tsHighIndex = 3, tsTurn = Constr turnReadyForOneStep []}
      thEntered = enterResolutionModel thReady lo1 hi1
      mkMoveTx inTh outAddr outTh lo hi sigs act =
        let thIn = TxInInfo thRef (TxOut (scrAddr gameV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (threadD inTh)))) Nothing)
            out = TxOut (scrAddr outAddr) (value (threadFloorLovelace - 200_000) [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (threadD outTh)))) Nothing
            tx = emptyTx {inputs = [thIn], outputs = [out], fee = 200_000, validRange = closedRange lo hi, signatories = sigs}
         in (tx, Constr 1 [act (inIdxOf tx thRef) 0])
      (revOpTx, revOpRed) = mkMoveTx th0A gameV1H thAfterDefA lo1 hi1 [] (\i o -> Constr 0 [I i, I o, buildTraceProof defStates 2])
      (revChATx, revChARed) = mkMoveTx thAfterDefA gameV1H thAfterChAgree lo2 hi2 [] (\i o -> Constr 1 [I i, I o, buildTraceProof chStatesAgree2 2])
      (revChDTx, revChDRed) = mkMoveTx thAfterDefD gameV1H thAfterChDiff lo2 hi2 [] (\i o -> Constr 1 [I i, I o, buildTraceProof chStatesDiff2 2])
      (enterTx, enterRed) = mkMoveTx thReady boundaryV1H thEntered lo1 hi1 [pkh proverH] (\i o -> Constr 2 [I i, I o])
      (toLo, toHi) = (startedAt + disputeSideClockMilliseconds + 1, startedAt + disputeSideClockMilliseconds + 100)
      (toOpTx, toOpRed) = mkMoveTx th0A timeoutV1H th0A toLo toHi [] (\i o -> Constr 3 [I i, I o])
      (earlyToTx, earlyToRed) = mkMoveTx th0A timeoutV1H th0A (startedAt + 100) (startedAt + 200) [] (\i o -> Constr 3 [I i, I o])
      expiryTx =
        emptyTx
          { inputs = [TxInInfo thRef (TxOut (scrAddr gameV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) NoOutputDatum Nothing)]
          , withdrawals = [(ScriptCredential (sh expiryV1H), 0)]
          }
      siblingIn = TxInInfo siblingRef (TxOut (scrAddr boundaryV1H) (value 2_000_000 [(cs casePolicyH, tn thName, 1)]) NoOutputDatum Nothing)
      d2Tx = revOpTx {inputs = revOpTx.inputs <> [siblingIn], outputs = [TxOut (scrAddr gameV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (threadD thAfterDefA)))) Nothing]}
   in [ spendCase params "RevealOperator (Anyone mover, single-input fee allowance)" Accept thRef revOpTx revOpRed
      , spendCase params "RevealChallenger (midpoint agrees -> raises low)" Accept thRef revChATx revChARed
      , spendCase params "RevealChallenger (midpoint disagrees -> lowers high)" Accept thRef revChDTx revChDRed
      , spendCase params "EnterResolution (ProverOnly -> boundary_v1)" Accept thRef enterTx enterRed
      , spendCase params "EnterChallengerTimeout (operator timed out -> timeout_v1)" Accept thRef toOpTx toOpRed
      , spendCase params "holder releases to expiry withdrawal" Accept thRef expiryTx (Constr 0 [I 0, I 0])
      , spendCase params "Cancel arm refused" Reject thRef revOpTx (Constr 0 [I 0, I 0])
      , spendCase params "EnterResolution without prover signature refused" Reject thRef enterTx {signatories = []} enterRed
      , spendCase params "EnterChallengerTimeout before clock expires refused" Reject thRef earlyToTx earlyToRed
      , spendCase params "RevealOperator routed to boundary_v1 refused" Reject thRef revOpTx {outputs = [TxOut (scrAddr boundaryV1H) (value (threadFloorLovelace - 200_000) [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (threadD thAfterDefA)))) Nothing]} revOpRed
      , spendCase params "D2: sibling input with same thread name refused" (AikenDefect "common.continue_validation_trace omits same-name sibling thread uniqueness") thRef d2Tx (Constr 1 [Constr 0 [I (inIdxOf d2Tx thRef), I 0, buildTraceProof defStates 2]])
      , spendCase params "ShapeOnly: EnterResolution extra field" (ShapeOnly "only input_index and output_index are read") thRef enterTx (Constr 1 [Constr 2 [I (inIdxOf enterTx thRef), I 0, I 9]])
      ]

-- 8. dispute_v1.main ----------------------------------------------------------

disputeCases :: [Case]
disputeCases =
  let (_hdrSpec, hdrD, _ek, hdrHash, claimD, _initS, _termS, chRoot, _chPrf, _iH, _tH) = mkClaimFixture
      params = [B sourceV1H, B threadPolicyH, B hubPolicyH]
      thRef = refAt 0x17 0
      siblingRef = refAt 0x17 1
      sqRef = refAt 0x92 0
      blockEnd = 1_700_000_000_000
      thName = "\x00\x00\x00\x50" <> hdrHash
      sqNodeDatum = Constr 0 [Constr 1 [Constr 0 [hdrD, I blockEnd, B (h32 0xdc), none, none]], none]
      sqRefIn = TxInInfo sqRef (TxOut (scrAddr sqPolicyH) (value 2_000_000 [(cs sqPolicyH, tn ("MBLC" <> hdrHash), 1)]) (inline sqNodeDatum) Nothing)
      pendingState = Constr 0 [B hdrHash, hdrD, claimD, B chRoot, I 4, I blockEnd]
      thIn = TxInInfo thRef (TxOut (scrAddr disputeV1H) (value caseFloorLovelace [(cs threadPolicyH, tn thName, 1)]) (inline (stepDatumD proverH none)) Nothing)
      out = TxOut (scrAddr sourceV1H) (value (caseFloorLovelace - 200_000) [(cs threadPolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some pendingState))) Nothing
      validTx =
        emptyTx
          { inputs = [thIn]
          , referenceInputs = [hubRefIn, sqRefIn]
          , outputs = [out]
          , fee = 200_000
          , signatories = [pkh proverH]
          }
      mkOpenRed tx cD rD sD =
        Constr 1 [Constr 0 [I (inIdxOf tx thRef), I 0, I (refIdxOf tx (refAt 0x91 0)), I (refIdxOf tx sqRef), cD, rD, sD]]
      validRed = mkOpenRed validTx claimD (B chRoot) (I 4)
      -- Cancel tx
      cancelTx0 =
        emptyTx
          { inputs = [thIn]
          , mint = [(cs threadPolicyH, tn thName, -1)]
          , signatories = [pkh proverH]
          , redeemers = [(Minting (cs threadPolicyH), Constr 2 [B thName])]
          }
      cancelRed = Constr 0 [I (inIdxOf cancelTx0 thRef), I (redIdxOf cancelTx0 {redeemers = (Spending thRef, I 0) : cancelTx0.redeemers} (Minting (cs threadPolicyH)))]
      -- Non-None prior state
      nonNoneIn = TxInInfo thRef (TxOut (scrAddr disputeV1H) (value caseFloorLovelace [(cs threadPolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (I 1)))) Nothing)
      -- Wrong header hash vs thread name
      badThName = "\x00\x00\x00\x50" <> h28 0xee
      badThIn = TxInInfo thRef (TxOut (scrAddr disputeV1H) (value caseFloorLovelace [(cs threadPolicyH, tn badThName, 1)]) (inline (stepDatumD proverH none)) Nothing)
      badThOut = TxOut (scrAddr sourceV1H) (value (caseFloorLovelace - 200_000) [(cs threadPolicyH, tn badThName, 1)]) (inline (stepDatumD proverH (some pendingState))) Nothing
      -- D2 sibling
      siblingIn = TxInInfo siblingRef (TxOut (scrAddr sourceV1H) (value 2_000_000 [(cs threadPolicyH, tn thName, 1)]) NoOutputDatum Nothing)
      d2Tx = validTx {inputs = [thIn, siblingIn], outputs = [TxOut (scrAddr sourceV1H) (value caseFloorLovelace [(cs threadPolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some pendingState))) Nothing]}
   in [ spendCase params "Open valid claim -> PendingValidationClaimV1 at source_v1" Accept thRef validTx validRed
      , spendCase params "Cancel burns thread token" Accept thRef cancelTx0 cancelRed
      , spendCase params "non-None prior state refused" Reject thRef validTx {inputs = [nonNoneIn]} validRed
      , spendCase params "thread name header hash mismatch refused" Reject thRef validTx {inputs = [badThIn], outputs = [badThOut]} validRed
      , spendCase params "wrong output target script refused" Reject thRef validTx {outputs = [TxOut (scrAddr gameV1H) (value (caseFloorLovelace - 200_000) [(cs threadPolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some pendingState))) Nothing]} validRed
      , spendCase params "invalid claim version refused" Reject thRef validTx (mkOpenRed validTx (Constr 0 [I 2, I 0, I 0, I 0]) (B chRoot) (I 4))
      , spendCase params "non-integer step_count refused" Reject thRef validTx {outputs = [TxOut (scrAddr sourceV1H) (value (caseFloorLovelace - 200_000) [(cs threadPolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (Constr 0 [B hdrHash, hdrD, claimD, B chRoot, B "\x04", I blockEnd])))) Nothing]} (mkOpenRed validTx claimD (B chRoot) (B "\x04"))
      , spendCase params "missing prover signature refused" Reject thRef validTx {signatories = []} validRed
      , spendCase params "D2: sibling input with same thread name refused" (AikenDefect "common.continue_validation_trace omits same-name sibling thread uniqueness") thRef d2Tx (mkOpenRed d2Tx claimD (B chRoot) (I 4))
      , spendCase params "ShapeOnly: Open with eighth field" (ShapeOnly "only the seven Open fields are read") thRef validTx (Constr 1 [Constr 0 [I (inIdxOf validTx thRef), I 0, I (refIdxOf validTx (refAt 0x91 0)), I (refIdxOf validTx sqRef), claimD, B chRoot, I 4, I 9]])
      ]

-- 9. source_v1.main -----------------------------------------------------------

sourceCases :: [Case]
sourceCases =
  let (_hdrSpec, hdrD, ek, hdrHash, claimD, _initS, termRejS, chRoot, chTermProof, initHash, termHash) = mkClaimFixture
      paramsFor cPol thPol = [B cPol, B bondV1H, I bondLovelace, B thPol, B protocolPolicy]
      params = paramsFor casePolicyH threadPolicyH
      thRef = refAt 0x18 0
      siblingRef = refAt 0x18 1
      blockEnd = 1_700_000_000_000
      openLo = blockEnd + 1_000
      openHi = blockEnd + 2_000
      thName = "\x00\x00\x00\x50" <> hdrHash
      pendingState = Constr 0 [B hdrHash, hdrD, claimD, B chRoot, I 4, I blockEnd]
      cid = caseNftNameModel hdrHash ek (toData thRef)
      bMarker = bondMarkerNameModel cid
      expectedCase = openCaseModel hdrHash ek chRoot 4 termHash proverH initHash openHi
      mkValidTx cPol thPol =
        let thIn = TxInInfo thRef (TxOut (scrAddr sourceV1H) (value caseFloorLovelace [(cs thPol, tn thName, 1)]) (inline (stepDatumD proverH (some pendingState))) Nothing)
            caseOut = TxOut (scrAddr cPol) (value caseFloorLovelace [(cs thPol, tn thName, 1), (cs cPol, tn cid, 1)]) (inline expectedCase) Nothing
            bondOut = TxOut (scrAddr bondV1H) (value bondLovelace [(cs cPol, tn bMarker, 1)]) (inline (bondDatumD hdrHash proverH cid)) Nothing
            tx = emptyTx {inputs = [thIn], referenceInputs = [protocolRef 44 155_381], outputs = [caseOut, bondOut], validRange = closedRange openLo openHi}
         in (tx, Constr 1 [Constr 0 [I (inIdxOf tx thRef), I 0, machineStateD termRejS, chTermProof]])
      (validTx, validRed) = mkValidTx casePolicyH threadPolicyH
      -- Reverse policy order (threadPolicy < caseV1Hash)
      (revOrderTx, revOrderRed) = mkValidTx (h28 0x35) (h28 0x25)
      -- Terminal Accepted refused
      termAccS = termRejS {msVerdict = verdictAccepted}
      -- Cancel
      thInBase = head validTx.inputs
      cancelTx0 =
        emptyTx
          { inputs = [thInBase]
          , mint = [(cs threadPolicyH, tn thName, -1)]
          , signatories = [pkh proverH]
          , redeemers = [(Minting (cs threadPolicyH), Constr 2 [B thName])]
          }
      cancelRed = Constr 0 [I (inIdxOf cancelTx0 thRef), I (redIdxOf cancelTx0 {redeemers = (Spending thRef, I 0) : cancelTx0.redeemers} (Minting (cs threadPolicyH)))]
      -- Two bond outputs refused
      dupBondTx = validTx {outputs = validTx.outputs <> [validTx.outputs !! 1]}
      -- Underpaid bond
      lowBondTx = validTx {outputs = [head validTx.outputs, TxOut (scrAddr bondV1H) (value (bondLovelace - 1) [(cs casePolicyH, tn bMarker, 1)]) (inline (bondDatumD hdrHash proverH cid)) Nothing]}
      -- Reference script on case output
      refScrCaseTx = validTx {outputs = [(head validTx.outputs) {txOutReferenceScript = Just (ScriptHash (toBuiltin (h28 0x99)))}, validTx.outputs !! 1]}
      -- D2 sibling
      siblingIn = TxInInfo siblingRef (TxOut (scrAddr disputeV1H) (value 2_000_000 [(cs threadPolicyH, tn thName, 1)]) NoOutputDatum Nothing)
      d2Tx = validTx {inputs = [thInBase, siblingIn]}
   in [ spendCase params "VerifySource valid normal multi-redeemer claim -> CaseV1 + bond" Accept thRef validTx validRed
      , spendCase params "missing protocol params" Reject thRef validTx {referenceInputs = []} validRed
      , spendCase params "case bound to stale fees" Reject thRef validTx {referenceInputs = [protocolRef 45 155_381]} validRed
      , spendCase (paramsFor (h28 0x35) (h28 0x25)) "VerifySource with reversed policy order (threadPolicy < caseV1Hash)" Accept thRef revOrderTx revOrderRed
      , spendCase params "Cancel burns thread token" Accept thRef cancelTx0 cancelRed
      , spendCase params "terminal verdict Accepted refused" Reject thRef validTx (Constr 1 [Constr 0 [I (inIdxOf validTx thRef), I 0, machineStateD termAccS, chTermProof]])
      , spendCase params "open window expired refused" Reject thRef validTx {validRange = closedRange (blockEnd + maxDisputeDurationMilliseconds) (blockEnd + maxDisputeDurationMilliseconds + 100)} validRed
      , spendCase params "two bond outputs refused" Reject thRef dupBondTx validRed
      , spendCase params "underpaid bond refused" Reject thRef lowBondTx validRed
      , spendCase params "reference script on case output refused" Reject thRef refScrCaseTx validRed
      , spendCase params "case lovelace below case floor refused" Reject thRef validTx {outputs = [TxOut (scrAddr casePolicyH) (value (caseFloorLovelace - 1) [(cs threadPolicyH, tn thName, 1), (cs casePolicyH, tn cid, 1)]) (inline expectedCase) Nothing, validTx.outputs !! 1]} validRed
      , spendCase params "D2: sibling input with same thread name refused" (AikenDefect "source_v1.ak omits same-name sibling thread uniqueness") thRef d2Tx (Constr 1 [Constr 0 [I (inIdxOf d2Tx thRef), I 0, machineStateD termRejS, chTermProof]])
      , spendCase params "ShapeOnly: VerifySource with fifth field" (ShapeOnly "only the four VerifySource fields are read") thRef validTx (Constr 1 [Constr 0 [I (inIdxOf validTx thRef), I 0, machineStateD termRejS, chTermProof, I 9]])
      ]

-- 10. award_v1.main -----------------------------------------------------------

awardCases :: ([Case], [Case])
awardCases =
  let params = [B casePolicyH, B hubPolicyH, B expiryV1H]
      cid = h32 0xb1
      recName = threadTokenNameModel cid defenderH
      recRef = refAt 0x19 0
      caseRef = refAt 0x19 1
      thRef = refAt 0x19 2
      actRef = refAt 0x93 0
      retRef = refAt 0x93 1
      receiptD = Constr 0 [B cid, B defenderH, Constr winnerChallengerWins [], B proverH]
      recIn = TxInInfo recRef (TxOut (scrAddr awardV1H) (value fraudProofOutputLovelace [(cs awardV1H, tn recName, 1)]) (inline receiptD) Nothing)
      caseIn = TxInInfo caseRef (TxOut (scrAddr casePolicyH) (value 5_000_000 [(cs casePolicyH, tn cid, 1)]) NoOutputDatum Nothing)
      -- Mint: MintReceipt
      mintRecTx = emptyTx {inputs = [caseIn], mint = [(cs awardV1H, tn recName, 1)]}
      mintRecRed = Constr 0 [I (inIdxOf mintRecTx caseRef)]
      -- Mint: BurnReceipt (SlashedForThisLoss Active & Retired)
      slashRed rIdx = Constr 4 [Constr 0 [I 0, I 0, I 0, I 0, Constr 1 [I rIdx]]]
      burnActTx0 = emptyTx {inputs = [recIn], referenceInputs = [hubRefIn], mint = [(cs awardV1H, tn recName, -1), (cs activeOpsH, tn ("MACT" <> defenderH), -1)]}
      burnActTx = burnActTx0 {redeemers = [(Minting (cs activeOpsH), slashRed (inIdxOf burnActTx0 recRef))]}
      burnActRed = Constr 1 [I (inIdxOf burnActTx recRef), I (refIdxOf burnActTx (refAt 0x91 0)), Constr 0 [Constr 0 []]]
      burnRetTx0 = emptyTx {inputs = [recIn], referenceInputs = [hubRefIn], mint = [(cs awardV1H, tn recName, -1), (cs retiredOpsH, tn ("MRET" <> defenderH), -1)]}
      burnRetTx = burnRetTx0 {redeemers = [(Minting (cs retiredOpsH), slashRed (inIdxOf burnRetTx0 recRef))]}
      burnRetRed = Constr 1 [I (inIdxOf burnRetTx recRef), I (refIdxOf burnRetTx (refAt 0x91 0)), Constr 0 [Constr 1 []]]
      -- Mint: BurnReceipt (DefenderAlreadySlashed — root elements with no link bracket every defender!)
      actRootIn = TxInInfo actRef (TxOut (scrAddr activeOpsH) (value 2_000_000 [(cs activeOpsH, tn "MIDGARD_ACTIVE_OPERATORS", 1)]) (inline (Constr 0 [Constr 0 [I 0], none])) Nothing)
      retRootIn = TxInInfo retRef (TxOut (scrAddr retiredOpsH) (value 2_000_000 [(cs retiredOpsH, tn "MIDGARD_RETIRED_OPERATORS", 1)]) (inline (Constr 0 [Constr 0 [I 0], none])) Nothing)
      burnAlreadyTx = emptyTx {inputs = [recIn], referenceInputs = [hubRefIn, actRootIn, retRootIn], mint = [(cs awardV1H, tn recName, -1)]}
      burnAlreadyRed = Constr 1 [I (inIdxOf burnAlreadyTx recRef), I (refIdxOf burnAlreadyTx (refAt 0x91 0)), Constr 1 [I (refIdxOf burnAlreadyTx actRef), I (refIdxOf burnAlreadyTx retRef)]]
      -- Active/retired nodes whose link == Some defenderH (so defender IS a member -> refused!)
      actHasDefIn = TxInInfo actRef (TxOut (scrAddr activeOpsH) (value 2_000_000 [(cs activeOpsH, tn "MIDGARD_ACTIVE_OPERATORS", 1)]) (inline (Constr 0 [Constr 0 [I 0], some (B defenderH)])) Nothing)
      retHasDefIn = TxInInfo retRef (TxOut (scrAddr retiredOpsH) (value 2_000_000 [(cs retiredOpsH, tn "MIDGARD_RETIRED_OPERATORS", 1)]) (inline (Constr 0 [Constr 0 [I 0], some (B defenderH)])) Nothing)
      mintCasesList =
        [ mintCase params "MintReceipt beside case_v1 input" Accept awardV1H mintRecTx mintRecRed
        , mintCase params "BurnReceipt via SlashedForThisLoss (Active)" Accept awardV1H burnActTx burnActRed
        , mintCase params "BurnReceipt via SlashedForThisLoss (Retired)" Accept awardV1H burnRetTx burnRetRed
        , mintCase params "BurnReceipt via DefenderAlreadySlashed" Accept awardV1H burnAlreadyTx burnAlreadyRed
        , mintCase params "MintReceipt with non-case input refused" Reject awardV1H mintRecTx {inputs = [recIn]} (Constr 0 [I 0])
        , mintCase params "BurnReceipt wrong slashing receipt_index refused" Reject awardV1H burnActTx0 {redeemers = [(Minting (cs activeOpsH), slashRed 9)]} burnActRed
        , mintCase params "BurnReceipt SlashedForThisLoss with non-slash directory redeemer refused" Reject awardV1H burnActTx0 {redeemers = [(Minting (cs activeOpsH), Constr 3 [I 0])]} burnActRed
        , mintCase params "BurnReceipt when defender in active list refused" Reject awardV1H burnAlreadyTx {referenceInputs = [hubRefIn, actHasDefIn, retRootIn]} burnAlreadyRed
        , mintCase params "BurnReceipt when defender in retired list refused" Reject awardV1H burnAlreadyTx {referenceInputs = [hubRefIn, actRootIn, retHasDefIn]} burnAlreadyRed
        , mintCase params "BurnReceipt with mint qty +1 refused" Reject awardV1H burnActTx {mint = [(cs awardV1H, tn recName, 1), (cs activeOpsH, tn ("MACT" <> defenderH), -1)]} burnActRed
        , mintCase params "ShapeOnly: MintReceipt with trailing field" (ShapeOnly "D1: only case_input_index is read on MintReceipt") awardV1H mintRecTx (Constr 0 [I (inIdxOf mintRecTx caseRef), I 99])
        , mintCase params "ShapeOnly: BurnReceipt with trailing field" (ShapeOnly "D1: only the 3 BurnReceipt fields are read") awardV1H burnActTx (Constr 1 [I (inIdxOf burnActTx recRef), I (refIdxOf burnActTx (refAt 0x91 0)), Constr 0 [Constr 0 []], I 99])
        ]
      -- Spend: CloseAwardedThread, SpendReceipt, expiry release
      thName = threadTokenNameModel cid defenderH
      thIn = TxInInfo thRef (TxOut (scrAddr awardV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (Constr 0 [I 1])))) Nothing)
      closeTx0 = emptyTx {inputs = [thIn, caseIn], mint = [(cs casePolicyH, tn thName, -1)]}
      closeTx = closeTx0 {redeemers = [(Spending caseRef, threadCloseRedeemerD 0 (inIdxOf closeTx0 thRef) winnerChallengerWins defenderH)]}
      closeRed = Constr 0 [I (inIdxOf closeTx thRef), I (inIdxOf closeTx caseRef)]
      spendRecTx = emptyTx {inputs = [recIn], mint = [(cs awardV1H, tn recName, -1)]}
      expiryTx = emptyTx {inputs = [thIn], withdrawals = [(ScriptCredential (sh expiryV1H), 0)]}
      badVerIn = TxInInfo thRef (TxOut (scrAddr awardV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline (stepDatumD proverH (some (Constr 0 [I 2])))) Nothing)
      spendCasesList =
        [ spendCase params "CloseAwardedThread closes into case as ChallengerWins" Accept thRef closeTx closeRed
        , spendCase params "SpendReceipt with matching burn" Accept recRef spendRecTx (Constr 1 [])
        , spendCase params "holder releases awarded thread to expiry" Accept thRef expiryTx (Constr 1 [])
        , spendCase params "CloseAwardedThread with winning version 2 refused" Reject thRef closeTx {inputs = [badVerIn, caseIn]} closeRed
        , spendCase params "CloseAwardedThread with wrong case outcome refused" Reject thRef closeTx0 {redeemers = [(Spending caseRef, threadCloseRedeemerD 0 (inIdxOf closeTx0 thRef) winnerDefenderWins defenderH)]} closeRed
        , spendCase params "SpendReceipt without burn refused" Reject recRef spendRecTx {mint = []} (Constr 1 [])
        , spendCase params "ShapeOnly: CloseAwardedThread with trailing field" (ShapeOnly "D1: only input_index and case_input_index are read") thRef closeTx (Constr 0 [I (inIdxOf closeTx thRef), I (inIdxOf closeTx caseRef), I 99])
        , spendCase params "ShapeOnly: SpendReceipt with trailing field" (ShapeOnly "D1: SpendReceipt has no fields read by the port") recRef spendRecTx (Constr 1 [I 99])
        ]
   in (mintCasesList, spendCasesList)

-- 11. case_v1.main ------------------------------------------------------------

caseV1Cases :: ([Case], [Case], [Case])
caseV1Cases =
  let params = [B hubPolicyH, B configPolicyH, B threadPolicyH, I bondLovelace, policyParam]
      caseRef = refAt 0x20 0
      openerRef = refAt 0x20 1
      bondRef = refAt 0x20 2
      thRef = refAt 0x20 3
      extraRef = refAt 0x20 4
      activeNodeRef = refAt 0x94 0
      startedAt = 10_000
      hdrHash = h28 0x11
      ek = eventKeyL2 (h32 0x12)
      cid = caseNftNameModel hdrHash ek (toData openerRef)
      bMarker = bondMarkerNameModel cid
      thTokName = "\x00\x00\x00\x50" <> hdrHash
      caseThreadName = threadTokenNameModel cid defenderH
      recName = caseThreadName
      -- Mint tests
      openerIn = TxInInfo openerRef (TxOut (scrAddr sourceV1H) (adaValue 5_000_000) NoOutputDatum Nothing)
      badOpenerIn = TxInInfo openerRef (TxOut (scrAddr disputeV1H) (adaValue 5_000_000) NoOutputDatum Nothing)
      mVerifyTx = emptyTx {inputs = [openerIn], referenceInputs = [configRef], mint = [(cs casePolicyH, tn cid, 1), (cs casePolicyH, tn bMarker, 1)]}
      mBurnTx = emptyTx {referenceInputs = [configRef], mint = [(cs casePolicyH, tn caseThreadName, -1)], withdrawals = [(ScriptCredential (sh expiryV1H), 0)]}
      cDummyIn = TxInInfo caseRef (TxOut (scrAddr casePolicyH) (adaValue 5_000_000) NoOutputDatum Nothing)
      mDefendTx = emptyTx {inputs = [cDummyIn], mint = [(cs casePolicyH, tn caseThreadName, 1)]}
      mintCasesList =
        [ mintCase params "mint VerifySource (case NFT + bond marker)" Accept casePolicyH mVerifyTx (Constr 0 [I 0, I 0])
        , mintCase params "mint BurnThreadToken beside expiry withdrawal" Accept casePolicyH mBurnTx (Constr 4 [])
        , mintCase params "mint Defend delegates to case spend input" Accept casePolicyH mDefendTx defendRed
        , mintCase params "mint VerifySource with non-source_v1 opener refused" Reject casePolicyH mVerifyTx {inputs = [badOpenerIn]} (Constr 0 [I 0, I 0])
        , mintCase params "mint VerifySource with unrelated second token refused" Reject casePolicyH mVerifyTx {mint = [(cs casePolicyH, tn cid, 1), (cs casePolicyH, tn (h32 0xff), 1)]} (Constr 0 [I 0, I 0])
        , mintCase params "mint BurnThreadToken without expiry withdrawal refused" Reject casePolicyH mBurnTx {withdrawals = []} (Constr 4 [])
        , mintCase params "mint Defend without case input refused" Reject casePolicyH mDefendTx {inputs = []} defendRed
        , mintCase params "ShapeOnly: mint VerifySource with trailing field" (ShapeOnly "D1: mint VerifySource reads only opener_input_index") casePolicyH mVerifyTx (Constr 0 [I 0, I 0, I 99])
        , mintCase params "ShapeOnly: mint BurnThreadToken with trailing field" (ShapeOnly "D1: mint BurnThreadToken reads no fields") casePolicyH mBurnTx (Constr 4 [I 99])
        ]
      -- Spend: Defend
      defStateSpec = defaultStateSpec phaseTerminal verdictAccepted
      defStates = [h32 0x10, h32 0x11, h32 0x12, h32 0x13, hashMachineStateModel defStateSpec]
      defRoot = buildTraceRoot defStates
      defProof = buildTraceProof defStates 4
      cOpen = openCaseSpec hdrHash ek (h32 0x33) 4 (h32 0x34) proverH (h32 0x10) startedAt
      newDefRoot = mpfRoot1 defenderH defenderH
      cDefended = cOpen {csOpenThreads = 1, csDefendersRoot = newDefRoot}
      (dLo, dHi) = (startedAt + 1_000, startedAt + 2_000)
      openedTh = openThreadSpec cOpen cid defenderH defRoot (hashMachineStateModel defStateSpec) dLo dHi
      activeNodeIn = TxInInfo activeNodeRef (TxOut (scrAddr activeOpsH) (value 2_000_000 [(cs activeOpsH, tn ("MACT" <> defenderH), 1)]) NoOutputDatum Nothing)
      caseOwnVal = value caseFloorLovelace [(cs threadPolicyH, tn thTokName, 1), (cs casePolicyH, tn cid, 1)]
      caseInOf csSpec = TxInInfo caseRef (TxOut (scrAddr casePolicyH) caseOwnVal (inline (caseD csSpec)) Nothing)
      openedThDatum3 = stepDatum3D proverH (some (threadD openedTh)) startedAt defenderH expiryV1H
      defendTx =
        emptyTx
          { inputs = [caseInOf cOpen]
          , referenceInputs = [configRef, hubRefIn, activeNodeIn]
          , outputs =
              [ TxOut (scrAddr casePolicyH) caseOwnVal (inline (caseD cDefended)) Nothing
              , TxOut (scrAddr gameV1H) (value threadFloorLovelace [(cs casePolicyH, tn caseThreadName, 1)]) (inline openedThDatum3) Nothing
              ]
          , mint = [(cs casePolicyH, tn caseThreadName, 1)]
          , validRange = closedRange dLo dHi
          , signatories = [pkh defenderH]
          }
      defendRed =
        Constr
          1
          [ I 0
          , I 1
          , I (refIdxOf defendTx activeNodeRef)
          , B defenderH
          , List []
          , B defRoot
          , machineStateD defStateSpec
          , defProof
          ]
      -- Spend: ThreadClose (DefenderWins, ChallengerWins, NeitherClaimValid)
      mkThreadCloseTx holderH outcomeTag extraIn =
        let thIn = TxInInfo thRef (TxOut (scrAddr holderH) (value threadFloorLovelace [(cs casePolicyH, tn caseThreadName, 1)]) NoOutputDatum Nothing)
            feeAllow = if extraIn then 0 else 200_000
            closedCase =
              case outcomeTag of
                0 -> cDefended {csOpenThreads = 0, csDefenderWon = True}
                1 -> cDefended {csOpenThreads = 0}
                _ -> cDefended {csOpenThreads = 0, csNeitherClaimValid = True}
            hasRec = outcomeTag /= 0
            recLov = if hasRec then fraudProofOutputLovelace else 0
            leftAddr = case outcomeTag of
              0 -> keyAddr defenderH
              1 -> keyAddr proverH
              _ -> treasuryAddr
            recD = Constr 0 [B cid, B defenderH, Constr outcomeTag [], B proverH]
            recOuts = [TxOut (scrAddr awardV1H) (value fraudProofOutputLovelace [(cs awardV1H, tn recName, 1)]) (inline recD) Nothing | hasRec]
            leftOut = TxOut leftAddr (adaValue (threadFloorLovelace - recLov - feeAllow)) (inline (toData thRef)) Nothing
            mints = (cs casePolicyH, tn caseThreadName, -1) : [(cs awardV1H, tn recName, 1) | hasRec]
            inps = [caseInOf cDefended, thIn] <> [TxInInfo extraRef (TxOut (keyAddr defender2H) (adaValue 2_000_000) NoOutputDatum Nothing) | extraIn]
            tx =
              emptyTx
                { inputs = inps
                , referenceInputs = [configRef]
                , outputs = TxOut (scrAddr casePolicyH) caseOwnVal (inline (caseD closedCase)) Nothing : (recOuts <> [leftOut])
                , fee = 200_000
                , mint = mints
                }
         in (tx, threadCloseRedeemerD 0 (inIdxOf tx thRef) outcomeTag defenderH)
      (tcDefTx, tcDefRed) = mkThreadCloseTx timeoutV1H winnerDefenderWins False
      (tcDef3Tx, tcDef3Red) = mkThreadCloseTx timeoutV1H winnerDefenderWins True
      (tcChTx, tcChRed) = mkThreadCloseTx awardV1H winnerChallengerWins False
      (tcNeitherBase, tcNeitherRed) = mkThreadCloseTx timeoutV1H winnerNeitherClaimValid False
      tcNeitherTx = withParams treasuryAddr Nothing tcNeitherBase
      newTreasury = keyAddr defender2H
      rotate tx = withParams newTreasury Nothing tx {referenceInputs = [configRef]}
      payNew tx = (rotate tx) {outputs = [if o.txOutAddress == treasuryAddr then o {txOutAddress = newTreasury} else o | o <- tx.outputs]}
      (tcBadHolderTx, tcBadHolderRed) = mkThreadCloseTx gameV1H winnerDefenderWins False
      -- Spend: CaseClose (Convicted, DefenderWon, NoValidClaim)
      bondIn = TxInInfo bondRef (TxOut (scrAddr bondV1H) (value bondLovelace [(cs casePolicyH, tn bMarker, 1)]) (inline (bondDatumD hdrHash proverH cid)) Nothing)
      afterDeadline = defenseDeadlineModel cOpen + 1
      -- Convicted: open_threads=0, defender_won=False, neither=False
      convictTx =
        let fpOut = TxOut (scrAddr fpAddrH) (value fraudProofOutputLovelace [(cs fpPolicyH, tn thTokName, 1)]) (inline (Constr 0 [B proverH])) Nothing
            lockOut = TxOut (scrAddr fpAddrH) (value fraudProofOutputLovelace [(cs casePolicyH, tn cid, 1), (cs casePolicyH, tn bMarker, 1)]) NoOutputDatum Nothing
            bondOut = TxOut (keyAddr proverH) (adaValue bondLovelace) (inline (toData bondRef)) Nothing
            remOut = TxOut (keyAddr proverH) (adaValue (caseFloorLovelace - 2 * fraudProofOutputLovelace - 200_000)) (inline (toData caseRef)) Nothing
         in emptyTx
              { inputs = [caseInOf cOpen, bondIn]
              , referenceInputs = [configRef, hubRefIn]
              , outputs = [bondOut, remOut, fpOut, lockOut]
              , fee = 200_000
              , mint = [(cs threadPolicyH, tn thTokName, -1), (cs fpPolicyH, tn thTokName, 1)]
              , validRange = fromLower afterDeadline
              }
      -- Case floor is 2M + 2M = 4M, and 2 * 2M = 4M, so fund case with 6M so remainder > 0!
      caseVal6M = value 6_000_000 [(cs threadPolicyH, tn thTokName, 1), (cs casePolicyH, tn cid, 1)]
      caseIn6M csSpec = TxInInfo caseRef (TxOut (scrAddr casePolicyH) caseVal6M (inline (caseD csSpec)) Nothing)
      convictTx6M =
        convictTx
          { inputs = [caseIn6M cOpen, bondIn]
          , outputs =
              [ TxOut (keyAddr proverH) (adaValue bondLovelace) (inline (toData bondRef)) Nothing
              , TxOut (keyAddr proverH) (adaValue (6_000_000 - 2 * fraudProofOutputLovelace - 200_000)) (inline (toData caseRef)) Nothing
              , convictTx.outputs !! 2
              , convictTx.outputs !! 3
              ]
          }
      convictRed = caseCloseRedeemerD (inIdxOf convictTx6M bondRef) 0 1
      -- Regression test: spending 2 Convicted case_v1 UTxOs with the SAME (threadPolicy, threadName)
      -- must be REJECTED by pnoOtherHolder (blocks thread-token detachment & bounty theft).
      -- With 3 inputs, feeAllow = 0 so remOut pays full (6M - 2 * fraudProofOutputLovelace).
      caseRef2 = refAt 0x20 5
      cid2 = h32 0xde
      thTokName2 = "\x00\x00\x00\x50" <> h28 0x22
      mkMultiConvictTx secondThreadName =
        let secondCaseIn = TxInInfo caseRef2 (TxOut (scrAddr casePolicyH) (value 6_000_000 [(cs threadPolicyH, tn secondThreadName, 1), (cs casePolicyH, tn cid2, 1)]) (inline (caseD cOpen)) Nothing)
            tx =
              convictTx6M
                { inputs = [caseIn6M cOpen, bondIn, secondCaseIn]
                , outputs =
                    [ head convictTx6M.outputs
                    , TxOut (keyAddr proverH) (adaValue (6_000_000 - 2 * fraudProofOutputLovelace)) (inline (toData caseRef)) Nothing
                    , convictTx6M.outputs !! 2
                    , convictTx6M.outputs !! 3
                    ]
                }
         in (tx, caseCloseRedeemerD (inIdxOf tx bondRef) 0 1)
      (multiConvictSameThreadTx, multiConvictSameThreadRed) = mkMultiConvictTx thTokName
      (multiConvictDiffThreadTx, multiConvictDiffThreadRed) = mkMultiConvictTx thTokName2
      -- DefenderWon: closes immediately even before deadline, burns all 3 tokens, bond -> treasury
      cDefWon = cOpen {csDefenderWon = True}
      defWonTx =
        withParams treasuryAddr Nothing emptyTx
          { inputs = [caseIn6M cDefWon, bondIn]
          , referenceInputs = [configRef]
          , outputs =
              [ TxOut treasuryAddr (adaValue bondLovelace) (inline (toData bondRef)) Nothing
              , TxOut (keyAddr proverH) (adaValue (6_000_000 - 200_000)) (inline (toData caseRef)) Nothing
              ]
          , fee = 200_000
          , mint = [(cs threadPolicyH, tn thTokName, -1), (cs casePolicyH, tn cid, -1), (cs casePolicyH, tn bMarker, -1)]
          , validRange = fromLower (startedAt + 1)
          }
      defWonRed = caseCloseRedeemerD (inIdxOf defWonTx bondRef) 0 1
      -- NoValidClaim: past deadline, burns all 3 tokens, bond -> treasury
      cNeither = cOpen {csNeitherClaimValid = True}
      neitherCloseTx = defWonTx {inputs = [caseIn6M cNeither, bondIn], validRange = fromLower afterDeadline}
      cAlreadyDef = cOpen {csDefendersRoot = newDefRoot}
      noActiveTokRef = TxInInfo activeNodeRef (TxOut (scrAddr activeOpsH) (adaValue 2_000_000) NoOutputDatum Nothing)
      appendField d = case d of
        Constr t fs -> Constr t (fs <> [I 99])
        _ -> error "appendField: expected Constr"
      defendSpendCasesList =
        [ spendCase params "Defend adds defender and opens 3-field StepDatum thread at game_v1" Accept caseRef defendTx defendRed
        , spendCase params "Defend without defender signature refused" Reject caseRef defendTx {signatories = []} defendRed
        , spendCase params "Defend by duplicate defender refused" Reject caseRef defendTx {inputs = [caseInOf cAlreadyDef]} defendRed
        , spendCase params "Defend without active operator token refused" Reject caseRef defendTx {referenceInputs = [configRef, hubRefIn, noActiveTokRef]} defendRed
        , spendCase params "Defend with underpaid thread floor refused" Reject caseRef defendTx {outputs = [head defendTx.outputs, TxOut (scrAddr gameV1H) (value (threadFloorLovelace - 1) [(cs casePolicyH, tn caseThreadName, 1)]) (inline openedThDatum3) Nothing]} defendRed
        , spendCase params "Defend with legacy 2-field StepDatum refused" Reject caseRef defendTx {outputs = [head defendTx.outputs, TxOut (scrAddr gameV1H) (value threadFloorLovelace [(cs casePolicyH, tn caseThreadName, 1)]) (inline (stepDatumD proverH (some (threadD openedTh)))) Nothing]} defendRed
        , spendCase params "Defend with mutated expiry script hash in header refused" Reject caseRef defendTx {outputs = [head defendTx.outputs, TxOut (scrAddr gameV1H) (value threadFloorLovelace [(cs casePolicyH, tn caseThreadName, 1)]) (inline (stepDatum3D proverH (some (threadD openedTh)) startedAt defenderH (h28 0xee))) Nothing]} defendRed
        , spendCase params "ShapeOnly: Defend with trailing field" (ShapeOnly "D1: only the 8 Defend fields are read") caseRef defendTx (appendField defendRed)
        ]
      spendCasesList =
        [ spendCase params "ThreadClose DefenderWins (2-input fee allowance, no receipt)" Accept caseRef tcDefTx tcDefRed
        , spendCase params "ThreadClose DefenderWins (3-input zero fee allowance)" Accept caseRef tcDef3Tx tcDef3Red
        , spendCase params "ThreadClose ChallengerWins (mints receipt to award_v1)" Accept caseRef tcChTx tcChRed
        , spendCase params "ThreadClose NeitherClaimValid (receipt + leftover to treasury)" Accept caseRef tcNeitherTx tcNeitherRed
        , spendCase params "ThreadClose pays key treasury" Accept caseRef (payNew tcNeitherTx) tcNeitherRed
        , spendCase params "ThreadClose refuses old treasury" Reject caseRef (rotate tcNeitherTx) tcNeitherRed
        , spendCase params "ThreadClose needs parameters for treasury" Reject caseRef tcNeitherBase tcNeitherRed
        , spendCase params "ThreadClose from unauthorized holder (game_v1) refused" Reject caseRef tcBadHolderTx tcBadHolderRed
        , spendCase params "ThreadClose underpaid leftover refused" Reject caseRef tcDefTx {outputs = [head tcDefTx.outputs, TxOut (keyAddr defenderH) (adaValue (threadFloorLovelace - 200_000 - 1)) (inline (toData thRef)) Nothing]} tcDefRed
        , spendCase params "ThreadClose ChallengerWins missing receipt mint refused" Reject caseRef tcChTx {mint = [(cs casePolicyH, tn caseThreadName, -1)]} tcChRed
        , spendCase params "ShapeOnly: ThreadClose with trailing field" (ShapeOnly "D1: only the 4 ThreadClose fields are read") caseRef tcDefTx (appendField tcDefRed)
        , spendCase params "CaseClose Convicted (locks NFT+marker, mints fraud proof, refunds bond)" Accept caseRef convictTx6M convictRed
        , spendCase params "CaseClose DefenderWon (burns all 3 tokens, bond to treasury)" Accept caseRef defWonTx defWonRed
        , spendCase params "CaseClose pays key treasury" Accept caseRef (payNew defWonTx) defWonRed
        , spendCase params "CaseClose refuses old treasury" Reject caseRef (rotate defWonTx) defWonRed
        , spendCase params "CaseClose needs parameters for forfeiture" Reject caseRef defWonTx {referenceInputs = [configRef]} defWonRed
        , spendCase params "CaseClose NoValidClaim (burns all 3 tokens, bond to treasury)" Accept caseRef neitherCloseTx defWonRed
        , spendCase params "CaseClose with open_threads > 0 refused" Reject caseRef convictTx6M {inputs = [caseIn6M cDefended, bondIn]} convictRed
        , spendCase params "CaseClose before defense deadline refused" Reject caseRef convictTx6M {validRange = fromLower (defenseDeadlineModel cOpen)} convictRed
        , spendCase params "CaseClose Convicted with wrong bond refund address refused" Reject caseRef convictTx6M {outputs = TxOut treasuryAddr (adaValue bondLovelace) (inline (toData bondRef)) Nothing : drop 1 convictTx6M.outputs} convictRed
        , spendCase params "CaseClose Convicted missing fraud_proof mint refused" Reject caseRef convictTx6M {mint = [(cs threadPolicyH, tn thTokName, -1)]} convictRed
        , spendCase params "CaseClose Convicted missing lock output refused" Reject caseRef convictTx6M {outputs = take 3 convictTx6M.outputs} convictRed
        , spendCase params "CaseClose Convicted underpaid remainder refused" Reject caseRef convictTx6M {outputs = [head convictTx6M.outputs, TxOut (keyAddr proverH) (adaValue (6_000_000 - 2 * fraudProofOutputLovelace - 200_000 - 1)) (inline (toData caseRef)) Nothing, convictTx6M.outputs !! 2, convictTx6M.outputs !! 3]} convictRed
        , spendCase params "CaseClose Convicted with 2nd case UTxO carrying same thread token refused (pnoOtherHolder)" Reject caseRef multiConvictSameThreadTx multiConvictSameThreadRed
        , spendCase params "CaseClose Convicted with 2nd case UTxO carrying distinct thread token accepted (pnoOtherHolder control)" Accept caseRef multiConvictDiffThreadTx multiConvictDiffThreadRed
        , spendCase params "ShapeOnly: CaseClose with trailing field" (ShapeOnly "D1: only the 3 CaseClose fields are read") caseRef convictTx6M (appendField convictRed)
        , spendCase params "spend VerifySource arm refused" Reject caseRef defendTx (Constr 0 [I 0, I 0])
        , spendCase params "spend BurnThreadToken arm refused" Reject caseRef defendTx (Constr 4 [])
        ]
   in (mintCasesList, spendCasesList, defendSpendCasesList)

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  let (awardMint, awardSpend) = awardCases
      (caseMint, caseSpend, caseDefendSpend) = caseV1Cases
      pBond = [B casePolicyH]
      pExpiry = [B casePolicyH, I maxDisputeDurationMilliseconds]
      pConfig = [toData (refAt 0x13 0)]
      pTimeout = [B casePolicyH, B expiryV1H]
      pBoundary = [List (B . h28 . fromIntegral <$> [0xa0 .. 0xac :: Int]), B awardV1H, B casePolicyH, B expiryV1H]
      pGame = [B boundaryV1H, B timeoutV1H, B casePolicyH, B expiryV1H]
      pDispute = [B sourceV1H, B threadPolicyH, B hubPolicyH]
      pSource = [B casePolicyH, B bondV1H, I bondLovelace, B threadPolicyH, B protocolPolicy]
      pAward = [B casePolicyH, B hubPolicyH, B expiryV1H]
      pCase = [B hubPolicyH, B configPolicyH, B threadPolicyH, I bondLovelace, policyParam]
      t :: Text -> Text
      t x = "fraud_proofs/validation_trace/" <> x
   in testGroup
        "validation_trace_case (P081 + P082)"
        [ differentialPort ledger (t "proof_item_v1.main.else") proofItemCases
        , differentialPort ledger (t "dispute_bond_v1.main.spend") disputeBondCases
        , differentialPort ledger (t "dispute_bond_v1.main.else") (purposeCases pBond)
        , differentialPort ledger (t "thread_expiry_v1.main.withdraw") threadExpiryCases
        , differentialPort ledger (t "thread_expiry_v1.main.else") (withdrawOnlyElseCases pExpiry)
        , differentialPort ledger (t "case_config_v1.main.mint") caseConfigCases
        , differentialPort ledger (t "case_config_v1.main.else") (mintOnlyElseCases pConfig)
        , differentialPort ledger (t "timeout_v1.main.spend") timeoutCases
        , differentialPort ledger (t "timeout_v1.main.else") (purposeCases pTimeout)
        , differentialPort ledger (t "boundary_v1.main.spend") boundaryCases
        , differentialPort ledger (t "boundary_v1.main.else") (purposeCases pBoundary)
        , differentialPort ledger (t "game_v1.main.spend") gameCases
        , differentialPort ledger (t "game_v1.main.else") (purposeCases pGame)
        , differentialPort ledger (t "dispute_v1.main.spend") disputeCases
        , differentialPort ledger (t "dispute_v1.main.else") (purposeCases pDispute)
        , differentialPort ledger (t "source_v1.main.spend") sourceCases
        , differentialPort ledger (t "source_v1.main.else") (purposeCases pSource)
        , differentialPort ledger (t "award_v1.main.mint") awardMint
        , differentialPort ledger (t "award_v1.main.spend") awardSpend
        , differentialPort ledger (t "award_v1.main.else") (mintAndSpendElseCases pAward)
        , differentialPort ledger (t "case_v1.main.mint") caseMint
        , differentialPort ledger (t "case_v1.main.spend") caseSpend
        , differentialPort ledger (t "case_v1.main.spend") caseDefendSpend
        , differentialPort ledger (t "case_v1.main.else") (mintAndSpendElseCases pCase)
        ]
