{-# LANGUAGE OverloadedStrings #-}

{- | End-to-end validation-trace thread expiry & 3-field @StepDatum@ suite
(Phase 6 Item 3):

1. **Universal sweep across ALL 209 VT dispute-thread @.spend@ validators**
   in 'preprodScripts' (203 Aiken-paired + 6 Wave-5 Plutarch-only): verifies
   every validator accepts @rTag == 0@ with a 3-field @StepDatum@, thread token
   on @ownOutRef@, and @Rewarding (ScriptCredential expiryHash)@ in
   @tx.withdrawals@ (within L1 ExUnits limits), and rejects both missing
   @expiryHash@ withdrawal and missing @threadPolicy@ token on @ownOutRef@.
2. **End-to-end 82.4 ADA defender reserve refund & immutability suite**:
   * Co-executes @thread_expiry_v1.main.withdraw@ AND each holder @.spend@
     validator across all 6 lifecycle stages (@game_v1@, @boundary_v1@,
     @compact_binding_v1@, @cek_core_arm_compute@, @cek_core_staged_msm_loop@,
     and @award_v1@) refunding @>= 82.4 ADA@ (minus @<= 1.2 ADA@ single-input
     fee allowance), plus @None@-inner-state (@StepDatum.data == None@) spend
     expiry across both @pwithVtSpendUnpacked@ and direct-expiry holders.
   * Verifies @thread_expiry_v1@ rejects early expiry, missing thread burn,
     insufficient refund, wrong payee, wrong/missing refund datum, missing
     @StepDatum@ field 2, case-input co-spend, and multi-thread co-spend.
   * Verifies @pcontinueValidationTrace@ rejects mutating any field of
     @ThreadExpiryHeaderV1@ or dropping field 2 across @game_v1@,
     @boundary_v1@, @compact_binding_v1@, and @cek_core_arm_compute@.
-}
module Validators.FaultProofs.ValidationTraceExpiry (tests) where

import Data.Aeson (FromJSON (parseJSON), Value (Object), eitherDecodeFileStrict, withObject, (.:), (.:?))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Kernels.ValidationTraceCaseModel (
  MachineStateSpec (..),
  ThreadSpec (..),
  blake2b256,
  buildTraceProof,
  buildTraceRoot,
  defaultStateSpec,
  eventKeyL2,
  h28,
  h32,
  hashMachineStateModel,
  machineStateD,
  openCaseSpec,
  openThreadSpec,
  revealDefenderMidpointModel,
  serialiseDataBS,
  threadD,
  threadTokenNameModel,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ValidationTrace.Case qualified as VtCase
import Midgard.FaultProof.ValidationTrace.Core (
  phaseCanonicalDecode,
  phaseCompactBinding,
  phaseStaticLedgerRules,
  turnReadyForOneStep,
  verdictPending,
 )
import Midgard.FaultProof.ValidationTrace.Core qualified as VtCore
import Plutarch.Script (Script)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Extended (..),
  Interval (..),
  LowerBound (..),
  OutputDatum (..),
  POSIXTime (..),
  POSIXTimeRange,
  PubKeyHash (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TokenName (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef,
  UpperBound (..),
  toBuiltin,
  toData,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Testing.Differential (evaluated, preprodScripts, units)
import Testing.Tx (Tx (..), adaValue, emptyTx, rewardingContext, spendingContext, value)
import Validators.FaultProofs.StepCases (inline, refAt, some)
import Validators.FaultProofs.ValidationTraceCekCore1Model qualified as Cek1

-- Constants & protocol identities ---------------------------------------------

threadFloorLovelace, maxMoveFee, maxDisputeDurationMilliseconds :: Integer
threadFloorLovelace = VtCase.threadFloorLovelace preprodTesting
maxMoveFee = preprodTesting.maxDisputeMoveFeeLovelace
maxDisputeDurationMilliseconds = VtCore.maxDisputeDurationMilliseconds preprodTesting

l1CpuLimit, l1MemLimit :: Integer
l1CpuLimit = 10_000_000_000
l1MemLimit = 14_000_000

casePolicyH, hubPolicyH, gameV1H, boundaryV1H, awardV1H, timeoutV1H, expiryV1H :: ByteString
casePolicyH = h28 0x20
hubPolicyH = h28 0x40
gameV1H = h28 0x61
boundaryV1H = h28 0x62
awardV1H = h28 0x63
timeoutV1H = h28 0x64
expiryV1H = h28 0x66

compactBindingH, cekArmComputeH, cekMsmLoopH, resolver0H, settleH, dummyH :: ByteString
compactBindingH = h28 0x67
cekArmComputeH = h28 0x68
cekMsmLoopH = h28 0x69
resolver0H = h28 0xa0
settleH = h28 0xdd
dummyH = h28 0x99

proverH, defenderH, defender2H, altExpiryH :: ByteString
proverH = h28 0x81
defenderH = h28 0x82
defender2H = h28 0x83
altExpiryH = h28 0x6f

startedAtDefault :: Integer
startedAtDefault = 10_000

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

expiryHeaderOf :: Integer -> ByteString -> ByteString -> Data
expiryHeaderOf started defVkh expHash = Constr 0 [I started, B defVkh, B expHash]

defaultExpiryHeader :: Data
defaultExpiryHeader = expiryHeaderOf startedAtDefault defenderH expiryV1H

stepDatum3 :: ByteString -> Data -> Data -> Data
stepDatum3 prover stOpt expHdr = Constr 0 [B prover, stOpt, expHdr]

stepDatum2 :: ByteString -> Data -> Data
stepDatum2 prover stOpt = Constr 0 [B prover, stOpt]

lookupPort :: Text -> Script
lookupPort title =
  case Map.lookup title preprodScripts of
    Just s -> s
    Nothing -> error ("ValidationTraceExpiry: missing script " <> Text.unpack title)

evalBoolBudget :: Script -> [Data] -> Data -> (Bool, Integer, Integer)
evalBoolBudget script params ctxD =
  case evaluated script (params <> [ctxD]) of
    (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())), ExBudget cpu mem) ->
      (True, units cpu, units mem)
    (_, ExBudget cpu mem) ->
      (False, units cpu, units mem)

assertAcceptBudget :: String -> Script -> [Data] -> Data -> IO ()
assertAcceptBudget label script params ctxD = do
  let (ok, cpu, mem) = evalBoolBudget script params ctxD
  assertBool ("expected accept on " <> label) ok
  assertBool ("L1 CPU cap exceeded on " <> label <> ": " <> show cpu) (cpu < l1CpuLimit)
  assertBool ("L1 MEM cap exceeded on " <> label <> ": " <> show mem) (mem < l1MemLimit)

assertReject :: String -> Script -> [Data] -> Data -> IO ()
assertReject label script params ctxD = do
  let (ok, _, _) = evalBoolBudget script params ctxD
  assertBool ("expected reject on " <> label) (not ok)

-- Blueprint parameter discovery for universal 209-validator sweep -------------

data ParamSpec = ParamSpec
  { psTitle :: Text
  , psRef :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON ParamSpec where
  parseJSON = withObject "parameter" $ \o -> do
    t <- o .: "title"
    mSchema <- o .:? "schema"
    ref <- case mSchema of
      Just (Object sObj) -> sObj .:? "$ref"
      _ -> pure Nothing
    pure (ParamSpec t ref)

data ValidatorEntry = ValidatorEntry
  { veTitle :: Text
  , veParams :: [ParamSpec]
  }
  deriving stock (Eq, Show)

instance FromJSON ValidatorEntry where
  parseJSON = withObject "validator" $ \o ->
    ValidatorEntry <$> o .: "title" <*> (fromMaybe [] <$> o .:? "parameters")

newtype BlueprintParams = BlueprintParams [ValidatorEntry]
  deriving stock (Eq, Show)

instance FromJSON BlueprintParams where
  parseJSON = withObject "blueprint" $ \o -> BlueprintParams <$> o .: "validators"

nonDisputeThreadVtNames :: [Text]
nonDisputeThreadVtNames =
  [ "dispute_v1"
  , "source_v1"
  , "case_config_v1"
  , "case_v1"
  , "dispute_bond_v1"
  , "proof_item_v1"
  , "thread_expiry_v1"
  ]

isVtDisputeThreadSpend :: Text -> Bool
isVtDisputeThreadSpend title =
  case Text.stripPrefix "fraud_proofs/validation_trace/" title of
    Just rest
      | Text.isSuffixOf ".spend" rest ->
          Text.takeWhile (/= '.') rest `notElem` nonDisputeThreadVtNames
    _ -> False

paramValueFor :: ParamSpec -> Data
paramValueFor ps
  | "thread" `Text.isInfixOf` low && "policy" `Text.isInfixOf` low = B casePolicyH
  | "expiry" `Text.isInfixOf` low = B expiryV1H
  | maybe False ("List<" `Text.isInfixOf`) ps.psRef = List []
  | maybe False ("L1SlotConfigV1" `Text.isInfixOf`) ps.psRef = Constr 0 [I 0, I 0, I 1000]
  | ps.psRef == Just "#/definitions/Int" = I 0
  | low == "deployment_id" = B (h32 0xdd)
  | otherwise = B dummyH
  where
    low = Text.toLower ps.psTitle

paramsForSweep :: Map Text [ParamSpec] -> Text -> Either String [Data]
paramsForSweep bpParams title =
  case Map.lookup title bpParams of
    Nothing -> Left ("missing schema parameters for " <> Text.unpack title)
    Just specs -> Right (fmap paramValueFor specs)

-- Test 1: Universal sweep across all 210 VT dispute-thread .spend validators --

universalExpirySweepTest :: TestTree
universalExpirySweepTest =
  testCase "all 210 VT dispute-thread .spend validators release to thread_expiry_v1 on rTag == 0 and reject missing withdrawal or thread token" $ do
    let bpPath = "blueprint-schema.json"
    BlueprintParams entries <-
      eitherDecodeFileStrict bpPath
        >>= either (\err -> fail ("cannot read schema at " <> bpPath <> ": " <> err)) pure
    let bpParams = Map.fromList [(e.veTitle, e.veParams) | e <- entries]
        vtSpends = [(t, s) | (t, s) <- Map.toAscList preprodScripts, isVtDisputeThreadSpend t]
    assertEqual "exact VT dispute-thread .spend validator count" (210 :: Int) (length vtSpends)
    let ownRef = refAt 0x41 0
        thName = threadTokenNameModel (h32 0xac) defenderH
        datum3 = stepDatum3 proverH (some (Constr 0 [I 1])) defaultExpiryHeader
        expiryCred = ScriptCredential (sh expiryV1H)
        releaseRed = Constr 0 []
        inWithTok = TxInInfo ownRef (TxOut (scrAddr gameV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline datum3) Nothing)
        inNoTok = TxInInfo ownRef (TxOut (scrAddr gameV1H) (adaValue threadFloorLovelace) (inline datum3) Nothing)
        txAccept =
          emptyTx
            { inputs = [inWithTok]
            , withdrawals = [(expiryCred, 0)]
            , redeemers = [(Spending ownRef, releaseRed), (Rewarding expiryCred, I 0)]
            }
        txNoWithdrawal =
          emptyTx
            { inputs = [inWithTok]
            , redeemers = [(Spending ownRef, releaseRed)]
            }
        txNoToken =
          emptyTx
            { inputs = [inNoTok]
            , withdrawals = [(expiryCred, 0)]
            , redeemers = [(Spending ownRef, releaseRed), (Rewarding expiryCred, I 0)]
            }
        ctxAccept = toData (spendingContext txAccept ownRef)
        ctxNoWithdrawal = toData (spendingContext txNoWithdrawal ownRef)
        ctxNoToken = toData (spendingContext txNoToken ownRef)
        checkOne (title, script) =
          case paramsForSweep bpParams title of
            Left err -> [err]
            Right ps ->
              let (okA, cpuA, memA) = evalBoolBudget script ps ctxAccept
                  (okNoW, _, _) = evalBoolBudget script ps ctxNoWithdrawal
                  (okNoT, _, _) = evalBoolBudget script ps ctxNoToken
                  tStr = Text.unpack title
               in [tStr <> ": rTag==0 with expiry withdrawal rejected" | not okA]
                    <> [tStr <> ": CPU >= 10B (" <> show cpuA <> ")" | okA && cpuA >= l1CpuLimit]
                    <> [tStr <> ": MEM >= 14M (" <> show memA <> ")" | okA && memA >= l1MemLimit]
                    <> [tStr <> ": rTag==0 without expiry withdrawal accepted" | okNoW]
                    <> [tStr <> ": rTag==0 without thread token on ownOutRef accepted" | okNoT]
        failures = concatMap checkOne vtSpends
    case failures of
      [] -> pure ()
      _ ->
        assertFailure . unlines $
          ("universal expiry sweep failed (" <> show (length failures) <> " failures):")
            : take 25 failures

-- Shared fixtures for Test 2 (Refund + Immutability) --------------------------

hashWorkWitness :: Integer -> Integer -> ByteString -> ByteString
hashWorkWitness phaseTag pc wCbor =
  blake2b256 ("MidgardValidationWorkWitnessV1\x83" <> BS.cons (fromIntegral phaseTag) (serialiseDataBS (I pc) <> serialiseDataBS (B wCbor)))

hashOneStepEvidence :: Data -> Data -> ByteString
hashOneStepEvidence trans aux =
  blake2b256 ("MidgardValidationOneStepEvidenceV1" <> serialiseDataBS (List [trans, aux]))

sampleCoreBound :: (Data, Data, Data)
sampleCoreBound =
  let h01 = h32 0x01
      env1 = Cek1.envNodeH h01 Cek1.emptyEnvRootM 1
      compPre = Cek1.machineStateD 0 0 (Cek1.varTermH 1) env1 Cek1.emptyContRootM 0 100 100
      compPost = Cek1.machineStateD 2 0 env1 env1 Cek1.emptyContRootM 0 16_100 200
      compWit = Constr 0 [I 1]
      witHash = Cek1.blake (Cek1.serialiseD compWit)
      boundIn = Cek1.coreBoundD compPre compPost witHash 0 0 0 (Constr 0 [])
      boundOut = Cek1.coreBoundD compPre compPost witHash 0 0 1 (Constr 0 [])
      red = Cek1.continueRed (Cek1.verifyArm 0 0 compWit)
   in (boundIn, boundOut, red)

sampleThreadSpec :: ThreadSpec
sampleThreadSpec =
  let cid = h32 0xac
      cSpec = openCaseSpec (h28 0x01) (eventKeyL2 (h32 0x02)) (h32 0x03) 4 (h32 0x04) proverH (h32 0x05) startedAtDefault
   in openThreadSpec cSpec cid defenderH (h32 0x06) (h32 0x07) startedAtDefault startedAtDefault

sampleResolutionState :: (Data, Data, Data)
sampleResolutionState =
  let workCbor = "compact-binding-work"
      preSpec =
        (defaultStateSpec phaseCompactBinding verdictPending)
          { msWorkRoot = hashWorkWitness phaseCompactBinding 0 workCbor
          }
      postSpec = preSpec {msPhase = phaseStaticLedgerRules, msProgramCounter = 1}
      trans = Constr 0 [B workCbor, machineStateD postSpec]
      noAux = Constr 0 []
      chalHigh = hashMachineStateModel postSpec
      opHigh = h32 0x55
      resIn = Constr 0 [I 1, machineStateD preSpec, B opHigh, B chalHigh]
      prepOut = Constr 0 [I 1, resIn, B (hashOneStepEvidence trans noAux)]
      red = Constr 1 [Constr 0 [I 0, I 0, I 0, trans, noAux]]
   in (resIn, prepOut, red)

-- Test 2a: End-to-end 82.4 ADA defender reserve refund across all 6 stages ----

expiryRefundTests :: [TestTree]
expiryRefundTests =
  let expiryScript = lookupPort "fraud_proofs/validation_trace/thread_expiry_v1.main.withdraw"
      expiryParams = [B casePolicyH, I maxDisputeDurationMilliseconds]
      expiryCred = ScriptCredential (sh expiryV1H)
      cid = h32 0xac
      thName = threadTokenNameModel cid defenderH
      thRef = refAt 0x42 0
      (resStateD, _, _) = sampleResolutionState
      (coreBoundD, _, _) = sampleCoreBound
      winningStateD = Constr 0 [I 1]
      mkRefundTx holderH datumD feeVal refundLov =
        let thIn = TxInInfo thRef (TxOut (scrAddr holderH) (value threadFloorLovelace [(cs casePolicyH, tn thName, 1)]) (inline datumD) Nothing)
            refundOut = TxOut (keyAddr defenderH) (adaValue refundLov) (inline (toData thRef)) Nothing
         in emptyTx
              { inputs = [thIn]
              , outputs = [refundOut]
              , fee = feeVal
              , mint = [(cs casePolicyH, tn thName, -1)]
              , withdrawals = [(expiryCred, 0)]
              , validRange = fromLower (startedAtDefault + maxDisputeDurationMilliseconds + 1)
              , redeemers = [(Spending thRef, Constr 0 []), (Rewarding expiryCred, I 0)]
              }
      stageRefundWith :: String -> Text -> [Data] -> ByteString -> Data -> TestTree
      stageRefundWith label holderTitle holderParams holderH stateOpt =
        testCase ("e2e 82.4 ADA refund from " <> label <> " (holder + thread_expiry_v1)") $ do
          let datum3 = stepDatum3 proverH stateOpt defaultExpiryHeader
              tx = mkRefundTx holderH datum3 maxMoveFee (threadFloorLovelace - maxMoveFee)
              txNoW = tx {withdrawals = [], redeemers = [(Spending thRef, Constr 0 [])]}
              holderScript = lookupPort holderTitle
          assertAcceptBudget (label <> " [thread_expiry_v1]") expiryScript expiryParams (toData (rewardingContext tx expiryCred))
          assertAcceptBudget (label <> " [holder]") holderScript holderParams (toData (spendingContext tx thRef))
          assertReject (label <> " [holder without expiry withdrawal]") holderScript holderParams (toData (spendingContext txNoW thRef))
      stageRefundCase :: String -> Text -> [Data] -> ByteString -> Data -> TestTree
      stageRefundCase label holderTitle holderParams holderH innerState =
        stageRefundWith label holderTitle holderParams holderH (some innerState)
      noneStateD = Constr 1 []
      resolvers13 = List [B (h28 (fromIntegral (0xa0 + i))) | i <- [0 :: Int .. 12]]
      baseTx = mkRefundTx awardV1H (stepDatum3 proverH (some winningStateD) defaultExpiryHeader) 200_000 (threadFloorLovelace - 200_000)
      extraWalletIn = TxInInfo (refAt 0x42 2) (TxOut (keyAddr proverH) (adaValue 2_000_000) NoOutputDatum Nothing)
      caseIn = TxInInfo (refAt 0x42 1) (TxOut (scrAddr casePolicyH) (adaValue 5_000_000) NoOutputDatum Nothing)
      thName2 = threadTokenNameModel cid defender2H
      thIn2 = TxInInfo (refAt 0x42 3) (TxOut (scrAddr gameV1H) (value threadFloorLovelace [(cs casePolicyH, tn thName2, 1)]) (inline (stepDatum3 proverH (some (threadD sampleThreadSpec)) defaultExpiryHeader)) Nothing)
      fullRefundOut = TxOut (keyAddr defenderH) (adaValue threadFloorLovelace) (inline (toData thRef)) Nothing
      wCtx tx = toData (rewardingContext tx expiryCred)
   in [ stageRefundCase
          "game_v1 (CaseThreadV1)"
          "fraud_proofs/validation_trace/game_v1.main.spend"
          [B boundaryV1H, B timeoutV1H, B casePolicyH, B expiryV1H]
          gameV1H
          (threadD sampleThreadSpec)
      , stageRefundCase
          "boundary_v1 (CaseThreadV1)"
          "fraud_proofs/validation_trace/boundary_v1.main.spend"
          [resolvers13, B awardV1H, B casePolicyH, B expiryV1H]
          boundaryV1H
          (threadD sampleThreadSpec)
      , stageRefundCase
          "compact_binding_v1 (ProverOnly phase-prepare ValidationResolutionStateV1)"
          "fraud_proofs/validation_trace/compact_binding_v1.main.spend"
          [List [B resolver0H], B casePolicyH]
          compactBindingH
          resStateD
      , stageRefundCase
          "cek_core_arm_compute (ProverOnly CEK CoreBound)"
          "fraud_proofs/validation_trace/cek_core_arm_compute.main.spend"
          [B settleH, B casePolicyH]
          cekArmComputeH
          coreBoundD
      , stageRefundCase
          "cek_core_staged_msm_loop (Wave-5 CEK loop CoreBound)"
          "fraud_proofs/validation_trace/cek_core_staged_msm_loop.main.spend"
          [B settleH, B casePolicyH]
          cekMsmLoopH
          coreBoundD
      , stageRefundCase
          "award_v1 (WinningValidationResolutionStateV1)"
          "fraud_proofs/validation_trace/award_v1.main.spend"
          [B casePolicyH, B hubPolicyH, B expiryV1H]
          awardV1H
          winningStateD
      , stageRefundWith
          "game_v1 (None inner state)"
          "fraud_proofs/validation_trace/game_v1.main.spend"
          [B boundaryV1H, B timeoutV1H, B casePolicyH, B expiryV1H]
          gameV1H
          noneStateD
      , stageRefundWith
          "boundary_v1 (None inner state)"
          "fraud_proofs/validation_trace/boundary_v1.main.spend"
          [resolvers13, B awardV1H, B casePolicyH, B expiryV1H]
          boundaryV1H
          noneStateD
      , stageRefundWith
          "compact_binding_v1 (None inner state, pwithVtSpendUnpacked)"
          "fraud_proofs/validation_trace/compact_binding_v1.main.spend"
          [List [B resolver0H], B casePolicyH]
          compactBindingH
          noneStateD
      , stageRefundWith
          "cek_core_arm_compute (None inner state, pwithVtSpendUnpacked)"
          "fraud_proofs/validation_trace/cek_core_arm_compute.main.spend"
          [B settleH, B casePolicyH]
          cekArmComputeH
          noneStateD
      , testCase "sole-input fee capped at 1.2 ADA (maxDisputeMoveFeeLovelace)" $ do
          let txOk = mkRefundTx awardV1H (stepDatum3 proverH (some winningStateD) defaultExpiryHeader) (maxMoveFee + 500_000) (threadFloorLovelace - maxMoveFee)
              txBad = mkRefundTx awardV1H (stepDatum3 proverH (some winningStateD) defaultExpiryHeader) (maxMoveFee + 500_000) (threadFloorLovelace - maxMoveFee - 1)
          assertAcceptBudget "fee cap exact" expiryScript expiryParams (wCtx txOk)
          assertReject "fee cap exceeded by 1 lovelace" expiryScript expiryParams (wCtx txBad)
      , testCase "multi-input expiry requires full 82.4 ADA refund (zero fee allowance)" $ do
          let txOk = baseTx {inputs = baseTx.inputs <> [extraWalletIn], outputs = [fullRefundOut]}
              txBad = baseTx {inputs = baseTx.inputs <> [extraWalletIn]}
          assertAcceptBudget "multi-input full refund" expiryScript expiryParams (wCtx txOk)
          assertReject "multi-input fee deduction refused" expiryScript expiryParams (wCtx txBad)
      , testCase "rejects early expiry (lowerBound == started_at + case_duration_ms)" $
          assertReject
            "early expiry"
            expiryScript
            expiryParams
            (wCtx (baseTx {validRange = fromLower (startedAtDefault + maxDisputeDurationMilliseconds)}))
      , testCase "rejects missing thread token burn (-1)" $
          assertReject "missing burn" expiryScript expiryParams (wCtx (baseTx {mint = []}))
      , testCase "rejects insufficient refund to defender_vkh" $
          assertReject
            "underpaid refund"
            expiryScript
            expiryParams
            (wCtx (baseTx {outputs = [TxOut (keyAddr defenderH) (adaValue (threadFloorLovelace - 200_001)) (inline (toData thRef)) Nothing]}))
      , testCase "rejects refund to wrong payee" $
          assertReject
            "wrong payee"
            expiryScript
            expiryParams
            (wCtx (baseTx {outputs = [TxOut (keyAddr proverH) (adaValue threadFloorLovelace) (inline (toData thRef)) Nothing]}))
      , testCase "rejects wrong refund inline datum" $
          assertReject
            "wrong refund datum"
            expiryScript
            expiryParams
            (wCtx (baseTx {outputs = [TxOut (keyAddr defenderH) (adaValue threadFloorLovelace) (inline (I 0)) Nothing]}))
      , testCase "rejects missing refund datum" $
          assertReject
            "missing refund datum"
            expiryScript
            expiryParams
            (wCtx (baseTx {outputs = [TxOut (keyAddr defenderH) (adaValue threadFloorLovelace) NoOutputDatum Nothing]}))
      , testCase "rejects legacy 2-field StepDatum missing field 2 (ThreadExpiryHeaderV1)" $ do
          let tx2 = mkRefundTx awardV1H (stepDatum2 proverH (some winningStateD)) 200_000 (threadFloorLovelace - 200_000)
          assertReject "2-field StepDatum" expiryScript expiryParams (wCtx tx2)
      , testCase "rejects case input co-spent with thread expiry" $
          assertReject "case input present" expiryScript expiryParams (wCtx (baseTx {inputs = baseTx.inputs <> [caseIn], outputs = [fullRefundOut]}))
      , testCase "rejects two thread inputs co-spent in one expiry tx" $
          assertReject "two thread inputs" expiryScript expiryParams (wCtx (baseTx {inputs = baseTx.inputs <> [thIn2], outputs = [fullRefundOut]}))
      ]

-- Test 2b: pcontinueValidationTrace ThreadExpiryHeaderV1 immutability suite ---

immutabilityGroup ::
  String ->
  Text ->
  [Data] ->
  TxOutRef ->
  (Data -> Data -> Tx) ->
  TestTree
immutabilityGroup label title params ownRef mkTx =
  let script = lookupPort title
      sCtx inDat outDat = toData (spendingContext (mkTx inDat outDat) ownRef)
      validIn = defaultExpiryHeader
      mutStarted = expiryHeaderOf (startedAtDefault + 1) defenderH expiryV1H
      mutDefender = expiryHeaderOf startedAtDefault defender2H expiryV1H
      mutExpiry = expiryHeaderOf startedAtDefault defenderH altExpiryH
   in testGroup
        label
        [ testCase "accepts 3-field StepDatum preserving ThreadExpiryHeaderV1" $
            assertAcceptBudget (label <> " baseline") script params (sCtx (Constr 0 [validIn]) (Constr 0 [validIn]))
        , testCase "rejects mutating started_at in ThreadExpiryHeaderV1" $
            assertReject (label <> " mut started_at") script params (sCtx (Constr 0 [validIn]) (Constr 0 [mutStarted]))
        , testCase "rejects mutating defender_vkh in ThreadExpiryHeaderV1" $
            assertReject (label <> " mut defender_vkh") script params (sCtx (Constr 0 [validIn]) (Constr 0 [mutDefender]))
        , testCase "rejects mutating thread_expiry_v1 in ThreadExpiryHeaderV1" $
            assertReject (label <> " mut expiryHash") script params (sCtx (Constr 0 [validIn]) (Constr 0 [mutExpiry]))
        , testCase "rejects dropping field 2 to 2-field output StepDatum" $
            assertReject (label <> " drop output header") script params (sCtx (Constr 0 [validIn]) (Constr 1 []))
        , testCase "rejects legacy 2-field input StepDatum" $
            assertReject (label <> " 2-field input") script params (sCtx (Constr 1 []) (Constr 1 []))
        ]

mkDatumFromOpt :: ByteString -> Data -> Data -> Data
mkDatumFromOpt prover inner = \case
  Constr 0 [hdr] -> stepDatum3 prover (some inner) hdr
  _ -> stepDatum2 prover (some inner)

immutabilityTests :: [TestTree]
immutabilityTests =
  let thRef = refAt 0x43 0
      cid = h32 0xaf
      thName = threadTokenNameModel cid defenderH
      tokVal lov = value lov [(cs casePolicyH, tn thName, 1)]

      -- 1. game_v1 (Anyone mover: RevealOperator)
      defStates = [h32 0x10, h32 0x11, h32 0x12, h32 0x13, h32 0x14]
      chStates = [h32 0x10, h32 0x11, h32 0x12, h32 0x23, h32 0x24]
      cGame = openCaseSpec (h28 0x01) (eventKeyL2 (h32 0x02)) (buildTraceRoot chStates) 4 (h32 0x24) proverH (h32 0x10) startedAtDefault
      thGameIn = openThreadSpec cGame cid defenderH (buildTraceRoot defStates) (h32 0x14) startedAtDefault startedAtDefault
      (gLo, gHi) = (startedAtDefault + 1_000, startedAtDefault + 2_000)
      thGameOut = revealDefenderMidpointModel thGameIn 2 (h32 0x12) gLo gHi
      gameRed = Constr 1 [Constr 0 [I 0, I 0, buildTraceProof defStates 2]]
      mkGameTx inOpt outOpt =
        emptyTx
          { inputs = [TxInInfo thRef (TxOut (scrAddr gameV1H) (tokVal threadFloorLovelace) (inline (mkDatumFromOpt proverH (threadD thGameIn) inOpt)) Nothing)]
          , outputs = [TxOut (scrAddr gameV1H) (tokVal (threadFloorLovelace - 200_000)) (inline (mkDatumFromOpt proverH (threadD thGameOut) outOpt)) Nothing]
          , fee = 200_000
          , validRange = closedRange gLo gHi
          , redeemers = [(Spending thRef, gameRed)]
          }

      -- 2. boundary_v1 (ProverOnly mover: PrepareResolution)
      resolvers13 = [h28 (fromIntegral (0xa0 + i)) | i <- [0 :: Int .. 12]]
      preSpec0 = defaultStateSpec phaseCanonicalDecode verdictPending
      preHash0 = hashMachineStateModel preSpec0
      cBound = openCaseSpec (h28 0x01) (eventKeyL2 (h32 0x02)) (h32 0x03) 4 (h32 0x72) proverH preHash0 startedAtDefault
      thBoundIn =
        (openThreadSpec cBound cid defenderH (h32 0x06) (h32 0x71) startedAtDefault startedAtDefault)
          { tsLowIndex = 3
          , tsHighIndex = 4
          , tsAgreedLowHash = preHash0
          , tsDefenderHighHash = h32 0x71
          , tsChallengerHighHash = h32 0x72
          , tsTurn = Constr turnReadyForOneStep []
          }
      boundResOut = Constr 0 [I 1, machineStateD preSpec0, B (h32 0x71), B (h32 0x72)]
      boundRed = Constr 1 [Constr 0 [I 0, I 0, Constr 0 [machineStateD preSpec0]]]
      mkBoundaryTx inOpt outOpt =
        emptyTx
          { inputs = [TxInInfo thRef (TxOut (scrAddr boundaryV1H) (tokVal threadFloorLovelace) (inline (mkDatumFromOpt proverH (threadD thBoundIn) inOpt)) Nothing)]
          , outputs = [TxOut (scrAddr resolver0H) (tokVal (threadFloorLovelace - 200_000)) (inline (mkDatumFromOpt proverH boundResOut outOpt)) Nothing]
          , fee = 200_000
          , signatories = [pkh proverH]
          , redeemers = [(Spending thRef, boundRed)]
          }

      -- 3. compact_binding_v1 (ProverOnly phase-prepare)
      (resIn, prepOut, prepRed) = sampleResolutionState
      mkPrepareTx inOpt outOpt =
        emptyTx
          { inputs = [TxInInfo thRef (TxOut (scrAddr compactBindingH) (tokVal threadFloorLovelace) (inline (mkDatumFromOpt proverH resIn inOpt)) Nothing)]
          , outputs = [TxOut (scrAddr resolver0H) (tokVal (threadFloorLovelace - 200_000)) (inline (mkDatumFromOpt proverH prepOut outOpt)) Nothing]
          , fee = 200_000
          , signatories = [pkh proverH]
          , redeemers = [(Spending thRef, prepRed)]
          }

      -- 4. cek_core_arm_compute (ProverOnly CEK core step)
      (boundIn, boundOut, coreRed) = sampleCoreBound
      mkCekCoreTx inOpt outOpt =
        emptyTx
          { inputs = [TxInInfo thRef (TxOut (scrAddr cekArmComputeH) (tokVal threadFloorLovelace) (inline (mkDatumFromOpt proverH boundIn inOpt)) Nothing)]
          , outputs = [TxOut (scrAddr settleH) (tokVal (threadFloorLovelace - 200_000)) (inline (mkDatumFromOpt proverH boundOut outOpt)) Nothing]
          , fee = 200_000
          , signatories = [pkh proverH]
          , redeemers = [(Spending thRef, coreRed)]
          }
   in [ immutabilityGroup
          "game_v1 (RevealOperator, Anyone)"
          "fraud_proofs/validation_trace/game_v1.main.spend"
          [B boundaryV1H, B timeoutV1H, B casePolicyH, B expiryV1H]
          thRef
          mkGameTx
      , immutabilityGroup
          "boundary_v1 (PrepareResolution, ProverOnly)"
          "fraud_proofs/validation_trace/boundary_v1.main.spend"
          [List (B <$> resolvers13), B awardV1H, B casePolicyH, B expiryV1H]
          thRef
          mkBoundaryTx
      , immutabilityGroup
          "compact_binding_v1 (phase-prepare, ProverOnly)"
          "fraud_proofs/validation_trace/compact_binding_v1.main.spend"
          [List [B resolver0H], B casePolicyH]
          thRef
          mkPrepareTx
      , immutabilityGroup
          "cek_core_arm_compute (CEK core step, ProverOnly)"
          "fraud_proofs/validation_trace/cek_core_arm_compute.main.spend"
          [B settleH, B casePolicyH]
          thRef
          mkCekCoreTx
      ]

-- Top-level test tree ---------------------------------------------------------

tests :: TestTree
tests =
  testGroup
    "Validation-trace expiry & 3-field StepDatum (Phase 6 Item 3)"
    [ universalExpirySweepTest
    , testGroup "End-to-end 82.4 ADA defender reserve refund across all 6 stages" expiryRefundTests
    , testGroup "ThreadExpiryHeaderV1 immutability across pcontinueValidationTrace" immutabilityTests
    ]
