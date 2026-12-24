{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Direct Plutarch validator tests for the Wave-5 PV11 staged CEK validators:

* @fraud_proofs/validation_trace/cek_core_staged_msm_loop.main@ (tags 92 & 93:
  multi-hop G1/G2 @multiScalarMul@ success on arm 31, unequal-length trailing
  points & trailing scalars, and out-of-bound scalar failure on arm 36).
* @fraud_proofs/validation_trace/cek_core_staged_expmod_gcd.main@ (tag 87:
  1-hop @e < 0 && gcd(b, m) > 1@ divisor-certificate failure on arm 36, and
  compacted-operand @expModInteger@ success including O(1) @m == 1@ on arm 31).

Every accepting test asserts L1 ExUnits (@<= 10B CPU@, @<= 14M MEM@), and script
size tests assert compiled byte length @<= 15,872 B@.
-}
module Validators.FaultProofs.ValidationTraceCekPv11Msm (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Kernels.VmWitness1Model qualified as VmW
import Midgard.FaultProof.ValidationTrace.Core (phaseCek)
import Plutarch.Script (serialiseScript)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusLedgerApi.V3 (
  Credential (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TxInInfo (..),
  toBuiltin,
  toData,
 )
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (evaluated, preprodScripts, units)
import Testing.Tx (Tx (..), emptyTx, mintingContext, rewardingContext, spendingContext)
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTraceCekCore1Model
import Validators.FaultProofs.ValidationTraceCekRestModel qualified as RestM
import Validators.FaultProofs.ValidationTraceNativeScriptsModel qualified as NsM

tests :: TestTree
tests =
  testGroup
    "Wave-5 PV11 CEK staged MSM & expModInteger validators (2 validators)"
    [ testGroup "Script size limits (<= 15,872 B)" sizeTests
    , testGroup "cek_core_staged_msm_loop (tags 92/93, arm 31 & arm 36)" msmTests
    , testGroup "cek_core_staged_expmod_gcd (tag 87, arm 31 & arm 36)" expModTests
    , testGroup "Trigger B end-to-end (120x G1 & 65x G2 full 6-validator CEK pipeline)" triggerBTests
    , testGroup "Failure reachability (failure_roots slots 3 & 7 -> loop -> settle)" failureReachabilityTests
    ]

-- Titles, parameters & direct evaluation harness -------------------------------

msmTitle, expModTitle :: Text
msmTitle = "fraud_proofs/validation_trace/cek_core_staged_msm_loop.main"
expModTitle = "fraud_proofs/validation_trace/cek_core_staged_expmod_gcd.main"

params2 :: [Data]
params2 = [B settleHashBS, B threadPolicyBS]

sizeTests :: [TestTree]
sizeTests =
  [ sizeCase (msmTitle <> ".spend")
  , sizeCase (expModTitle <> ".spend")
  ]
  where
    sizeCase :: Text -> TestTree
    sizeCase key = testCase (show key <> " <= 15,872 B") $ do
      let script = case Map.lookup key preprodScripts of
            Just s -> s
            Nothing -> error ("sizeCase: missing " <> show key)
          sz = SBS.length (serialiseScript script)
      assertBool ("script size " <> show sz <> " exceeds 15,872 B") (sz <= 15_872)

portSpendWith :: Text -> String -> [Data] -> Tx -> Bool -> TestTree
portSpendWith title label ps tx expectAccept = testCase label $ do
  let script = case Map.lookup (title <> ".spend") preprodScripts of
        Just s -> s
        Nothing -> error ("portSpendWith: missing " <> show title)
      ctx = spendingContext tx ownRefV3
      (res, ExBudget cpu mem) = evaluated script (ps <> [toData ctx])
      accepted = case res of
        Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> True
        _ -> False
  if expectAccept
    then do
      assertBool ("expected Plutarch accept on " <> label) accepted
      assertBool
        ("L1 CPU cap exceeded on " <> label <> ": " <> show (units cpu))
        (units cpu <= 10_000_000_000)
      assertBool
        ("L1 MEM cap exceeded on " <> label <> ": " <> show (units mem))
        (units mem <= 14_000_000)
    else assertBool ("expected Plutarch reject on " <> label) (not accepted)

portSpend :: Text -> String -> Tx -> Bool -> TestTree
portSpend title label tx expectAccept = portSpendWith title label params2 tx expectAccept

portElseReject :: Text -> String -> Data -> TestTree
portElseReject title label ctxD = testCase label $ do
  let script = case Map.lookup (title <> ".else") preprodScripts of
        Just s -> s
        Nothing -> error ("portElseReject: missing " <> show title)
      (res, _) = evaluated script (params2 <> [ctxD])
      accepted = case res of
        Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> True
        _ -> False
  assertBool ("expected .else reject on " <> label) (not accepted)

mintElseCtx, rewardElseCtx :: Data
mintElseCtx =
  toData $
    mintingContext
      ( emptyTx
          { mint = [(threadPolicyCs, tokName, 1)]
          , redeemers = [(Minting threadPolicyCs, cancelRed)]
          }
      )
      threadPolicyCs
rewardElseCtx =
  toData $
    rewardingContext
      ( emptyTx
          { withdrawals = [(ScriptCredential inHash, 0)]
          , redeemers = [(Rewarding (ScriptCredential inHash), cancelRed)]
          }
      )
      (ScriptCredential inHash)

-- Shared model helpers ---------------------------------------------------------

listIntTypeBS, listG1TypeBS, listG2TypeBS, blsG1TypeBS, blsG2TypeBS :: ByteString
listIntTypeBS = "\x9f\x05\x00\xff"
listG1TypeBS = "\x9f\x05\x09\xff"
listG2TypeBS = "\x9f\x05\x0a\xff"
blsG1TypeBS = "\x9f\x09\xff"
blsG2TypeBS = "\x9f\x0a\xff"

g1GenBS, g2GenBS, g1InfBS, g2InfBS :: ByteString
g1GenBS = hexBS "97f1d3a73197d7942695638c4fa9ac0fc3688c4f9774b905a14e3a3f171bac586c55e83ff97a1aeffb3af00adb22c6bb"
g2GenBS = hexBS "93e02b6052719f607dacd3a088274f65596bd0d09920b61ab5da61bbdc7f5049334cf11213945d57e5ac7d055d042b7e024aa2b2f08f0a91260805272dc51051c6e47ad4fa403b02b4510b647ae3d1770bac0326a805bbefd48056c8c121bdb8"
g1InfBS = BS.cons 0xc0 (BS.replicate 47 0)
g2InfBS = BS.cons 0xc0 (BS.replicate 95 0)

g1ScaleGen :: Integer -> ByteString
g1ScaleGen k =
  let g1 = Builtins.bls12_381_G1_uncompress (Builtins.toBuiltin g1GenBS)
   in Builtins.fromBuiltin (Builtins.bls12_381_G1_compress (Builtins.bls12_381_G1_scalarMul k g1))

g2ScaleGen :: Integer -> ByteString
g2ScaleGen k =
  let g2 = Builtins.bls12_381_G2_uncompress (Builtins.toBuiltin g2GenBS)
   in Builtins.fromBuiltin (Builtins.bls12_381_G2_compress (Builtins.bls12_381_G2_scalarMul k g2))

seqSumD :: SeqSum -> Data
seqSumD sq = Constr 0 [B (seqRoot sq), I (seqLen sq), I (seqCbor sq), I (seqMem sq)]

firstItem :: [a] -> a
firstItem = \case
  x : _ -> x
  [] -> error "firstItem: empty list"

buildSeqSuffixes :: [Sum] -> [SeqSum]
buildSeqSuffixes = foldr (\hd acc -> case acc of sq : _ -> prependSeq hd sq : acc; [] -> [prependSeq hd emptyDataSeq]) [emptyDataSeq]

buildListLinks :: [Sum] -> [Data]
buildListLinks sums =
  let sufs = buildSeqSuffixes sums
   in case sufs of
        _ : tails -> zipWith listLinkD sums tails
        [] -> []

semG1V :: ByteString -> Data
semG1V bs = semV blsG1TypeBS (sumToData (bytesSum 48 (flatRootModel bs))) 18

semG2V :: ByteString -> Data
semG2V bs = semV blsG2TypeBS (sumToData (bytesSum 96 (flatRootModel bs))) 36

semIntListV :: [Integer] -> (Data, SeqSum, [SeqSum], [Data])
semIntListV xs =
  let sums = map intSum xs
      sufs = buildSeqSuffixes sums
      full = case sufs of s : _ -> s; [] -> emptyDataSeq
      mem = sum (map integerMemoryModel xs)
      val = semV listIntTypeBS (sumToData (listSum full)) mem
   in (val, full, sufs, buildListLinks sums)

semPtListV :: Bool -> [ByteString] -> (Data, SeqSum, [SeqSum])
semPtListV isG1 pts =
  let ptLen = if isG1 then 48 else 96
      ptMem = if isG1 then 18 else 36
      tc = if isG1 then listG1TypeBS else listG2TypeBS
      sums = map (\bs -> bytesSum ptLen (flatRootModel bs)) pts
      sufs = buildSeqSuffixes sums
      full = case sufs of s : _ -> s; [] -> emptyDataSeq
      val = semV tc (sumToData (listSum full)) (ptMem * toInteger (length pts))
   in (val, full, sufs)

semRootOf :: Data -> ByteString
semRootOf (Constr 1 [B tc, Constr 0 [B r, I cl, I _], I mem]) = constantHash (chunkRootModel tc) r cl r mem
semRootOf other = error ("semRootOf: unexpected " <> show other)

msmHopAct :: Integer -> Integer -> Data -> Integer -> Data -> Data
msmHopAct inIdx outIdx wit end hop = Constr 0 [I inIdx, I outIdx, wit, I end, hop]

msmStartD :: SeqSum -> SeqSum -> Data
msmStartD scFull ptFull =
  Constr 0 [Constr 0 [I (seqLen scFull), B (seqRoot scFull), I (seqLen ptFull), B (seqRoot ptFull)]]

msmSuccessHopD :: Data -> [Integer] -> SeqSum -> [ByteString] -> SeqSum -> Data
msmSuccessHopD startOpt scItems scTail ptItems ptTail =
  Constr 0 [startOpt, List (map I scItems), seqSumD scTail, List (map B ptItems), seqSumD ptTail]

msmStateD :: SeqSum -> SeqSum -> ByteString -> Integer -> Data
msmStateD scRemSq ptRemSq accBs totalSc =
  Constr 0 [B (seqRoot scRemSq), I (seqLen scRemSq), B (seqRoot ptRemSq), I (seqLen ptRemSq), B accBs, I totalSc]

msmFailStartD :: SeqSum -> Data
msmFailStartD scFull = Constr 0 [Constr 0 [I (seqLen scFull), B (seqRoot scFull)]]

msmFailHopD :: Data -> [Data] -> Data -> Data
msmFailHopD startOpt skips targetOpt = Constr 0 [startOpt, List skips, targetOpt]

msmBadTargetD :: Data -> Data -> Data -> Data
msmBadTargetD link node rawOpt = Constr 0 [Constr 0 [link, node, rawOpt]]

msmFailStateD :: SeqSum -> Integer -> Data
msmFailStateD scRemSq totalSc = Constr 0 [B (seqRoot scRemSq), I (seqLen scRemSq), I totalSc]

noneD :: Data
noneD = Constr 1 []

msmBudgetM :: Bool -> Integer -> (Integer, Integer)
msmBudgetM isG1 n =
  let sat x = min x 9_223_372_036_854_775_807
   in if isG1
        then (sat (321_837_444 + n * 25_087_669), 18)
        else (sat (617_887_431 + n * 67_302_824), 36)

expModBudgetM :: Integer -> Integer -> Integer -> (Integer, Integer)
expModBudgetM x y z =
  let sat v = min v 9_223_372_036_854_775_807
      cost = 607_153 + 231_697 * y * z + 53_144 * y * z * z
      rawCpu = if z < x then cost + cost `div` 2 else cost
   in (sat rawCpu, sat z)

dupSiblingTxOf :: Tx -> Tx
dupSiblingTxOf baseTx =
  let inOut = case baseTx.inputs of
        [TxInInfo _ o] -> o
        other -> error ("dupSiblingTxOf: unexpected inputs " <> show (length other))
   in baseTx {inputs = baseTx.inputs <> [TxInInfo (refOf 51) inOut]}

-- Suite A: cek_core_staged_msm_loop -------------------------------------------

msmTests :: [TestTree]
msmTests =
  let -- Helper to build arm-31 MSM pre/post/wit/facts
      mkMsmArm31 isG1 scs pts resBs cpuDelta memDelta =
        let tag = if isG1 then 92 else 93
            (scV, scFull, scSufs, _) = semIntListV scs
            (ptV, ptFull, ptSufs) = semPtListV isG1 pts
            resV = if isG1 then semG1V resBs else semG2V resBs
            (aR, aC) = argsRoot [semRootOf scV, semRootOf ptV]
            bR = builtinValH tag 0 aC aR
            rR = semRootOf resV
            pre = machineStateD 3 0 bR emptyEnvRootM (h32 0x22) 0 1_000 50
            post = machineStateD 1 0 rR emptyEnvRootM (h32 0x22) 0 (1_000 + cpuDelta) (50 + memDelta)
            wit = builtinSuccessWitD tag [scV, ptV] resV noMaterialD
            witH = blake (serialiseD wit)
            facts = semanticRootsOf aR aC rR bR [scV, ptV] resV
         in (pre, post, wit, witH, facts, scFull, scSufs, ptFull, ptSufs)

      -- A1: 12-pair G1 MSM across 2 hops (8 + 4) -> sum 1..12 = 78
      g1Sc12 = [1 .. 12 :: Integer]
      g1Pt12 = replicate 12 g1GenBS
      (g1Cpu12, g1Mem12) = msmBudgetM True 12
      g1Acc8 = g1ScaleGen 36
      g1Acc12 = g1ScaleGen 78
      (g1Pre12, g1Post12, g1Wit12, g1WitH12, g1Facts12, g1ScFull12, g1ScSufs12, g1PtFull12, g1PtSufs12) =
        mkMsmArm31 True g1Sc12 g1Pt12 g1Acc12 g1Cpu12 g1Mem12
      g1Hop0 = msmSuccessHopD (msmStartD g1ScFull12 g1PtFull12) (take 8 g1Sc12) (g1ScSufs12 !! 8) (take 8 g1Pt12) (g1PtSufs12 !! 8)
      g1St8 = msmStateD (g1ScSufs12 !! 8) (g1PtSufs12 !! 8) g1Acc8 12
      g1In0 = coreBoundD g1Pre12 g1Post12 g1WitH12 5 31 3 g1Facts12
      g1Mid = coreBoundD g1Pre12 g1Post12 g1WitH12 5 31 3 (loopFactsD g1Facts12 8 g1St8)
      g1Hop1 = msmSuccessHopD noneD (drop 8 g1Sc12) emptyDataSeq (drop 8 g1Pt12) emptyDataSeq
      g1Done = coreBoundD g1Pre12 g1Post12 g1WitH12 5 31 4 g1Facts12
      g1TxHop0 = mkCoreTx [] inHash g1In0 g1Mid (continueRed (msmHopAct 0 0 g1Wit12 8 g1Hop0))
      g1TxHop1 = mkCoreTx [] settleHash g1Mid g1Done (continueRed (msmHopAct 0 0 g1Wit12 12 g1Hop1))

      -- Negatives on A1
      g1BadMid = coreBoundD g1Pre12 g1Post12 g1WitH12 5 31 3 (loopFactsD g1Facts12 8 (msmStateD (g1ScSufs12 !! 8) (g1PtSufs12 !! 8) (g1ScaleGen 35) 12))
      g1BadAccTx = mkCoreTx [] inHash g1In0 g1BadMid (continueRed (msmHopAct 0 0 g1Wit12 8 g1Hop0))
      (g1Pre12BadRes, g1Post12BadRes, g1Wit12BadRes, g1WitH12BadRes, g1Facts12BadRes, _, _, _, _) =
        mkMsmArm31 True g1Sc12 g1Pt12 (g1ScaleGen 77) g1Cpu12 g1Mem12
      g1BadResMid = coreBoundD g1Pre12BadRes g1Post12BadRes g1WitH12BadRes 5 31 3 (loopFactsD g1Facts12BadRes 8 g1St8)
      g1BadResDone = coreBoundD g1Pre12BadRes g1Post12BadRes g1WitH12BadRes 5 31 4 g1Facts12BadRes
      g1BadResTx = mkCoreTx [] settleHash g1BadResMid g1BadResDone (continueRed (msmHopAct 0 0 g1Wit12BadRes 12 g1Hop1))
      g1BadBudPost = machineStateD 1 0 (semRootOf (semG1V g1Acc12)) emptyEnvRootM (h32 0x22) 0 (1_000 + g1Cpu12 - 1) (50 + g1Mem12)
      g1BadBudMid = coreBoundD g1Pre12 g1BadBudPost g1WitH12 5 31 3 (loopFactsD g1Facts12 8 g1St8)
      g1BadBudDone = coreBoundD g1Pre12 g1BadBudPost g1WitH12 5 31 4 g1Facts12
      g1BadBudTx = mkCoreTx [] settleHash g1BadBudMid g1BadBudDone (continueRed (msmHopAct 0 0 g1Wit12 12 g1Hop1))
      badScTailSq = SeqSum (h32 0xee) 4 0 0
      g1BadScTailHop0 = msmSuccessHopD (msmStartD g1ScFull12 g1PtFull12) (take 8 g1Sc12) badScTailSq (take 8 g1Pt12) (g1PtSufs12 !! 8)
      g1BadScTailMid = coreBoundD g1Pre12 g1Post12 g1WitH12 5 31 3 (loopFactsD g1Facts12 8 (msmStateD badScTailSq (g1PtSufs12 !! 8) g1Acc8 12))
      g1BadScTailTx = mkCoreTx [] inHash g1In0 g1BadScTailMid (continueRed (msmHopAct 0 0 g1Wit12 8 g1BadScTailHop0))
      badPtTailSq = SeqSum (h32 0xef) 4 0 0
      g1BadPtTailHop0 = msmSuccessHopD (msmStartD g1ScFull12 g1PtFull12) (take 8 g1Sc12) (g1ScSufs12 !! 8) (take 8 g1Pt12) badPtTailSq
      g1BadPtTailMid = coreBoundD g1Pre12 g1Post12 g1WitH12 5 31 3 (loopFactsD g1Facts12 8 (msmStateD (g1ScSufs12 !! 8) badPtTailSq g1Acc8 12))
      g1BadPtTailTx = mkCoreTx [] inHash g1In0 g1BadPtTailMid (continueRed (msmHopAct 0 0 g1Wit12 8 g1BadPtTailHop0))

      -- A2: 6-pair G2 MSM across 2 hops (4 + 2) -> sum 1..6 = 21
      g2Sc6 = [1 .. 6 :: Integer]
      g2Pt6 = replicate 6 g2GenBS
      (g2Cpu6, g2Mem6) = msmBudgetM False 6
      g2Acc4 = g2ScaleGen 10
      g2Acc6 = g2ScaleGen 21
      (g2Pre6, g2Post6, g2Wit6, g2WitH6, g2Facts6, g2ScFull6, g2ScSufs6, g2PtFull6, g2PtSufs6) =
        mkMsmArm31 False g2Sc6 g2Pt6 g2Acc6 g2Cpu6 g2Mem6
      g2Hop0 = msmSuccessHopD (msmStartD g2ScFull6 g2PtFull6) (take 4 g2Sc6) (g2ScSufs6 !! 4) (take 4 g2Pt6) (g2PtSufs6 !! 4)
      g2St4 = msmStateD (g2ScSufs6 !! 4) (g2PtSufs6 !! 4) g2Acc4 6
      g2In0 = coreBoundD g2Pre6 g2Post6 g2WitH6 5 31 3 g2Facts6
      g2Mid = coreBoundD g2Pre6 g2Post6 g2WitH6 5 31 3 (loopFactsD g2Facts6 4 g2St4)
      g2Hop1 = msmSuccessHopD noneD (drop 4 g2Sc6) emptyDataSeq (drop 4 g2Pt6) emptyDataSeq
      g2Done = coreBoundD g2Pre6 g2Post6 g2WitH6 5 31 4 g2Facts6
      g2TxHop0 = mkCoreTx [] inHash g2In0 g2Mid (continueRed (msmHopAct 0 0 g2Wit6 4 g2Hop0))
      g2TxHop1 = mkCoreTx [] settleHash g2Mid g2Done (continueRed (msmHopAct 0 0 g2Wit6 6 g2Hop1))

      -- A3a: Unequal lengths — 2 scalars with 25 G1 points (zip stops at 2, 23 trailing points never uncompressed!)
      trPtSc = [2, 3 :: Integer]
      trPtPts = replicate 25 g1GenBS
      (trPtCpu, trPtMem) = msmBudgetM True 2
      (trPtPre, trPtPost, trPtWit, trPtWitH, trPtFacts, trPtScFull, _, trPtFull, trPtSufs) =
        mkMsmArm31 True trPtSc trPtPts (g1ScaleGen 5) trPtCpu trPtMem
      trPtHop = msmSuccessHopD (msmStartD trPtScFull trPtFull) trPtSc emptyDataSeq (take 2 trPtPts) (trPtSufs !! 2)
      trPtTx =
        mkCoreTx
          []
          settleHash
          (coreBoundD trPtPre trPtPost trPtWitH 5 31 3 trPtFacts)
          (coreBoundD trPtPre trPtPost trPtWitH 5 31 4 trPtFacts)
          (continueRed (msmHopAct 0 0 trPtWit 2 trPtHop))

      -- A3b: Empty scalars with 20 G1 points -> infinity in 1 hop (end = 0)
      (empCpu, empMem) = msmBudgetM True 0
      (empPre, empPost, empWit, empWitH, empFacts, empScFull, _, empPtFull, _) =
        mkMsmArm31 True [] (replicate 20 g1GenBS) g1InfBS empCpu empMem
      empHop = msmSuccessHopD (msmStartD empScFull empPtFull) [] emptyDataSeq [] emptyDataSeq
      empTx =
        mkCoreTx
          []
          settleHash
          (coreBoundD empPre empPost empWitH 5 31 3 empFacts)
          (coreBoundD empPre empPost empWitH 5 31 4 empFacts)
          (continueRed (msmHopAct 0 0 empWit 0 empHop))

      -- A3c: Empty scalars with 15 G2 points -> G2 infinity in 1 hop (end = 0)
      (empG2Cpu, empG2Mem) = msmBudgetM False 0
      (empG2Pre, empG2Post, empG2Wit, empG2WitH, empG2Facts, empG2ScFull, _, empG2PtFull, _) =
        mkMsmArm31 False [] (replicate 15 g2GenBS) g2InfBS empG2Cpu empG2Mem
      empG2Hop = msmSuccessHopD (msmStartD empG2ScFull empG2PtFull) [] emptyDataSeq [] emptyDataSeq
      empG2Tx =
        mkCoreTx
          []
          settleHash
          (coreBoundD empG2Pre empG2Post empG2WitH 5 31 3 empG2Facts)
          (coreBoundD empG2Pre empG2Post empG2WitH 5 31 4 empG2Facts)
          (continueRed (msmHopAct 0 0 empG2Wit 0 empG2Hop))

      -- A4: Trailing scalars past points (4 scalars [2,3,7,9], 2 points) across 2 hops
      trScSc = [2, 3, 7, 9 :: Integer]
      trScPts = [g1GenBS, g1GenBS]
      (trScCpu, trScMem) = msmBudgetM True 4
      (trScPre, trScPost, trScWit, trScWitH, trScFacts, trScFull, trScSufs, trScPtFull, _) =
        mkMsmArm31 True trScSc trScPts (g1ScaleGen 5) trScCpu trScMem
      trScHop0 = msmSuccessHopD (msmStartD trScFull trScPtFull) [2, 3] (trScSufs !! 2) trScPts emptyDataSeq
      trScSt2 = msmStateD (trScSufs !! 2) emptyDataSeq (g1ScaleGen 5) 4
      trScIn0 = coreBoundD trScPre trScPost trScWitH 5 31 3 trScFacts
      trScMid = coreBoundD trScPre trScPost trScWitH 5 31 3 (loopFactsD trScFacts 2 trScSt2)
      trScHop1 = msmSuccessHopD noneD [7, 9] emptyDataSeq [] emptyDataSeq
      trScDone = coreBoundD trScPre trScPost trScWitH 5 31 4 trScFacts
      trScTx0 = mkCoreTx [] inHash trScIn0 trScMid (continueRed (msmHopAct 0 0 trScWit 2 trScHop0))
      trScTx1 = mkCoreTx [] settleHash trScMid trScDone (continueRed (msmHopAct 0 0 trScWit 4 trScHop1))

      -- A4 negative: trailing out-of-bound scalar 2^4095 past points rejected on arm 31
      blsBadScalar = (2 :: Integer) ^ (4095 :: Int)
      blsOkScalar = blsBadScalar - 1
      badTrSc = [2, blsBadScalar]
      (badTrCpu, badTrMem) = msmBudgetM True 2
      (badTrPre, badTrPost, badTrWit, badTrWitH, badTrFacts, badTrScFull, _, badTrPtFull, _) =
        mkMsmArm31 True badTrSc [g1GenBS] (g1ScaleGen 2) badTrCpu badTrMem
      badTrHop = msmSuccessHopD (msmStartD badTrScFull badTrPtFull) badTrSc emptyDataSeq [g1GenBS] emptyDataSeq
      badTrTx =
        mkCoreTx
          []
          settleHash
          (coreBoundD badTrPre badTrPost badTrWitH 5 31 3 badTrFacts)
          (coreBoundD badTrPre badTrPost badTrWitH 5 31 4 badTrFacts)
          (continueRed (msmHopAct 0 0 badTrWit 2 badTrHop))

      -- A5a: Arm 36 failure — 2-hop skip + exact boundary 2^4095 (G1, 4 scalars [1, 2, 2^4095, 4])
      fG1Scs = [1, 2, blsBadScalar, 4 :: Integer]
      (fG1ScV, fG1ScFull, fG1ScSufs, fG1Links) = semIntListV fG1Scs
      (fG1PtV, _, _) = semPtListV True [g1GenBS]
      (fG1Cpu, fG1Mem) = msmBudgetM True 4
      (fG1AR, fG1AC) = argsRoot [semRootOf fG1ScV, semRootOf fG1PtV]
      fG1Pre = machineStateD 3 0 (builtinValH 92 0 fG1AC fG1AR) emptyEnvRootM (h32 0x33) 0 1_000 50
      fG1Post = exactStateModel fG1Pre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 fG1Cpu fG1Mem
      fG1Wit = builtinFailureWitD 92 [fG1ScV, fG1PtV] noMaterialD
      fG1WitH = blake (serialiseD fG1Wit)
      fG1In0 = coreBoundD fG1Pre fG1Post fG1WitH 7 36 1 (Constr 0 [])
      fG1St2 = msmFailStateD (fG1ScSufs !! 2) 4
      fG1Mid = coreBoundD fG1Pre fG1Post fG1WitH 7 36 1 (loopFactsD (Constr 0 []) 2 fG1St2)
      fG1Done = coreBoundD fG1Pre fG1Post fG1WitH 7 36 2 (Constr 0 [])
      fG1Hop0 = msmFailHopD (msmFailStartD fG1ScFull) (take 2 fG1Links) noneD
      fG1Hop1 = msmFailHopD noneD [] (msmBadTargetD (fG1Links !! 2) (intNodeD blsBadScalar) (Constr 0 [B (serialiseD (I blsBadScalar))]))
      fG1Tx0 = mkCoreTx [] inHash fG1In0 fG1Mid (continueRed (msmHopAct 0 0 fG1Wit 2 fG1Hop0))
      fG1Tx1 = mkCoreTx [] settleHash fG1Mid fG1Done (continueRed (msmHopAct 0 0 fG1Wit 3 fG1Hop1))

      -- A5b: Arm 36 failure — 1-hop O(1) >10KB scalar 2^81920 (G2, rawCbor = None, memory >= 69)
      hugeScalar = (2 :: Integer) ^ (81920 :: Int)
      fG2Scs = [hugeScalar, 5 :: Integer]
      (fG2ScV, fG2ScFull, _, fG2Links) = semIntListV fG2Scs
      (fG2PtV, _, _) = semPtListV False [g2GenBS]
      (fG2Cpu, fG2Mem) = msmBudgetM False 2
      (fG2AR, fG2AC) = argsRoot [semRootOf fG2ScV, semRootOf fG2PtV]
      fG2Pre = machineStateD 3 0 (builtinValH 93 0 fG2AC fG2AR) emptyEnvRootM (h32 0x33) 0 1_000 50
      fG2Post = exactStateModel fG2Pre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 fG2Cpu fG2Mem
      fG2Wit = builtinFailureWitD 93 [fG2ScV, fG2PtV] noMaterialD
      fG2WitH = blake (serialiseD fG2Wit)
      fG2Hop = msmFailHopD (msmFailStartD fG2ScFull) [] (msmBadTargetD (firstItem fG2Links) (intNodeD hugeScalar) noneD)
      fG2Tx =
        mkCoreTx
          []
          settleHash
          (coreBoundD fG2Pre fG2Post fG2WitH 7 36 1 (Constr 0 []))
          (coreBoundD fG2Pre fG2Post fG2WitH 7 36 2 (Constr 0 []))
          (continueRed (msmHopAct 0 0 fG2Wit 1 fG2Hop))

      -- Arm 36 negatives: in-bound 2^4095 - 1 (Some & None), off-by-one budget, wrong points type, no-op skip
      (okScV, okScFull, _, okLinks) = semIntListV [blsOkScalar]
      (okCpu, okMem) = msmBudgetM True 1
      (okAR, okAC) = argsRoot [semRootOf okScV, semRootOf fG1PtV]
      okPre = machineStateD 3 0 (builtinValH 92 0 okAC okAR) emptyEnvRootM (h32 0x33) 0 1_000 50
      okPost = exactStateModel okPre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 okCpu okMem
      okWit = builtinFailureWitD 92 [okScV, fG1PtV] noMaterialD
      okWitH = blake (serialiseD okWit)
      okHopSome = msmFailHopD (msmFailStartD okScFull) [] (msmBadTargetD (firstItem okLinks) (intNodeD blsOkScalar) (Constr 0 [B (serialiseD (I blsOkScalar))]))
      okHopNone = msmFailHopD (msmFailStartD okScFull) [] (msmBadTargetD (firstItem okLinks) (intNodeD blsOkScalar) noneD)
      okTxSome = mkCoreTx [] settleHash (coreBoundD okPre okPost okWitH 7 36 1 (Constr 0 [])) (coreBoundD okPre okPost okWitH 7 36 2 (Constr 0 [])) (continueRed (msmHopAct 0 0 okWit 1 okHopSome))
      okTxNone = mkCoreTx [] settleHash (coreBoundD okPre okPost okWitH 7 36 1 (Constr 0 [])) (coreBoundD okPre okPost okWitH 7 36 2 (Constr 0 [])) (continueRed (msmHopAct 0 0 okWit 1 okHopNone))

      fG1BadBudPost = exactStateModel fG1Pre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 (fG1Cpu - 1) fG1Mem
      fG1BadBudTx =
        mkCoreTx
          []
          settleHash
          (coreBoundD fG1Pre fG1BadBudPost fG1WitH 7 36 1 (loopFactsD (Constr 0 []) 2 fG1St2))
          (coreBoundD fG1Pre fG1BadBudPost fG1WitH 7 36 2 (Constr 0 []))
          (continueRed (msmHopAct 0 0 fG1Wit 3 fG1Hop1))

      wrongPtWit = builtinFailureWitD 92 [fG2ScV, fG2PtV] noMaterialD
      wrongPtWitH = blake (serialiseD wrongPtWit)
      wrongPtTx =
        mkCoreTx
          []
          settleHash
          (coreBoundD fG2Pre fG2Post wrongPtWitH 7 36 1 (Constr 0 []))
          (coreBoundD fG2Pre fG2Post wrongPtWitH 7 36 2 (Constr 0 []))
          (continueRed (msmHopAct 0 0 wrongPtWit 1 fG2Hop))

      noOpFailHop = msmFailHopD (msmFailStartD fG1ScFull) [] noneD
      noOpFailTx =
        mkCoreTx
          []
          inHash
          fG1In0
          (coreBoundD fG1Pre fG1Post fG1WitH 7 36 1 (loopFactsD (Constr 0 []) 0 (msmFailStateD fG1ScFull 4)))
          (continueRed (msmHopAct 0 0 fG1Wit 0 noOpFailHop))

      -- Core protocol negatives on MSM: wrong pre.mode, wrong group, Cancel, D2 dup sibling
      badModePre = machineStateD 1 0 (h32 0x11) emptyEnvRootM (h32 0x22) 0 1_000 50
      badModeTx =
        mkCoreTx
          []
          settleHash
          (coreBoundD badModePre empPost empWitH 5 31 3 empFacts)
          (coreBoundD badModePre empPost empWitH 5 31 4 empFacts)
          (continueRed (msmHopAct 0 0 empWit 0 empHop))
      badGroupTx =
        mkCoreTx
          []
          settleHash
          (coreBoundD empPre empPost empWitH 7 31 3 empFacts)
          (coreBoundD empPre empPost empWitH 7 31 4 empFacts)
          (continueRed (msmHopAct 0 0 empWit 0 empHop))
      cancelMsmTx = empTx {redeemers = [(Spending ownRefV3, cancelRed)]}
      dupBase =
        mkCoreTxWithVal
          2_000_000
          2_000_000
          100_000
          []
          settleHash
          (OutputDatum (Datum (toBuiltin (stepDatumD (coreBoundD empPre empPost empWitH 5 31 3 empFacts)))))
          (OutputDatum (Datum (toBuiltin (stepDatumD (coreBoundD empPre empPost empWitH 5 31 4 empFacts)))))
          (continueRed (msmHopAct 0 0 empWit 0 empHop))
   in [ portSpend msmTitle "A1: 12-pair G1 MSM hop 0 (8 pairs, self-loop) accepted under L1 cap" g1TxHop0 True
      , portSpend msmTitle "A1: 12-pair G1 MSM hop 1 (4 pairs, settle) accepted under L1 cap" g1TxHop1 True
      , portSpend msmTitle "A2: 6-pair G2 MSM hop 0 (4 pairs, self-loop) accepted under L1 cap" g2TxHop0 True
      , portSpend msmTitle "A2: 6-pair G2 MSM hop 1 (2 pairs, settle) accepted under L1 cap" g2TxHop1 True
      , portSpend msmTitle "A3: 2 scalars + 25 G1 points stops at min (skips 23 trailing points)" trPtTx True
      , portSpend msmTitle "A3: 0 scalars + 20 G1 points settles to infinity in 1 hop" empTx True
      , portSpend msmTitle "A3: 0 scalars + 15 G2 points settles to G2 infinity in 1 hop" empG2Tx True
      , portSpend msmTitle "A4: 4 scalars + 2 G1 points hop 0 (2 paired)" trScTx0 True
      , portSpend msmTitle "A4: 4 scalars + 2 G1 points hop 1 (2 trailing scalars bound-checked)" trScTx1 True
      , portSpend msmTitle "A4 neg: trailing scalar 2^4095 past points rejected on arm 31" badTrTx False
      , portSpend msmTitle "A5: arm 36 G1 hop 0 skips 2 DataListNodeV1 links" fG1Tx0 True
      , portSpend msmTitle "A5: arm 36 G1 hop 1 halts on exact boundary 2^4095 with exact budget" fG1Tx1 True
      , portSpend msmTitle "A5: arm 36 G2 1-hop O(1) >10KB scalar 2^81920 (rawCbor = None)" fG2Tx True
      , portSpend msmTitle "neg: wrong intermediate accumulator (35*G1 vs 36*G1) rejected" g1BadAccTx False
      , portSpend msmTitle "neg: wrong final result (77*G1 vs 78*G1) rejected" g1BadResTx False
      , portSpend msmTitle "neg: off-by-one arm 31 CPU budget rejected" g1BadBudTx False
      , portSpend msmTitle "neg: tampered scalarsTail root rejected" g1BadScTailTx False
      , portSpend msmTitle "neg: tampered pointsTail root rejected" g1BadPtTailTx False
      , portSpend msmTitle "neg: arm 36 in-bound 2^4095 - 1 via Some(rawCbor) rejected" okTxSome False
      , portSpend msmTitle "neg: arm 36 in-bound 2^4095 - 1 via None (mem 68 < 69) rejected" okTxNone False
      , portSpend msmTitle "neg: arm 36 off-by-one failure CPU budget rejected" fG1BadBudTx False
      , portSpend msmTitle "neg: arm 36 List<BlsG2> points on G1 tag 92 rejected" wrongPtTx False
      , portSpend msmTitle "neg: arm 36 zero-progress skip loop rejected" noOpFailTx False
      , portSpend msmTitle "neg: wrong pre.mode (mode_return instead of mode_builtin) rejected" badModeTx False
      , portSpend msmTitle "neg: arm 31 with wrong group 7 rejected" badGroupTx False
      , portSpend msmTitle "neg: Cancel redeemer rejected" cancelMsmTx False
      , portSpend msmTitle "neg: D2 duplicate same-name sibling thread input rejected" (dupSiblingTxOf dupBase) False
      , portElseReject msmTitle ".else: minting purpose rejected" mintElseCtx
      , portElseReject msmTitle ".else: rewarding purpose rejected" rewardElseCtx
      ]

-- Suite B: cek_core_staged_expmod_gcd -----------------------------------------

expModTests :: [TestTree]
expModTests =
  let gcdMaterialD dn sp = Constr 1 [List dn, List [], List [], List sp]

      mkFailTxWithMat mat b e m cpuDelta memDelta =
        let bV = semIntV b
            eV = semIntV e
            mV = semIntV m
            (aR, aC) = argsRoot [semRootOf bV, semRootOf eV, semRootOf mV]
            pre = machineStateD 3 0 (builtinValH 87 0 aC aR) emptyEnvRootM (h32 0x44) 0 1_000 50
            post = exactStateModel pre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 cpuDelta memDelta
            wit = builtinFailureWitD 87 [bV, eV, mV] mat
            witH = blake (serialiseD wit)
         in mkCoreTx
              []
              settleHash
              (coreBoundD pre post witH 7 36 1 (Constr 0 []))
              (coreBoundD pre post witH 7 36 2 (Constr 0 []))
              (continueRed (verifyArm 0 0 wit))

      mkFailTx b e m d cpuDelta memDelta =
        let mat =
              gcdMaterialD
                [intNodeD b, intNodeD e, intNodeD m]
                [B (serialiseD (I b)), B (serialiseD (I e)), B (serialiseD (I m)), B (serialiseD (I d))]
         in mkFailTxWithMat mat b e m cpuDelta memDelta

      mkSuccess3Tx b e m res cpuDelta memDelta =
        let bV = semIntV b
            eV = semIntV e
            mV = semIntV m
            resV = semIntV res
            mat =
              materialD
                [intNodeD b, intNodeD e, intNodeD m]
                []
                []
                [B (serialiseD (I b)), B (serialiseD (I e)), B (serialiseD (I m))]
            (aR, aC) = argsRoot [semRootOf bV, semRootOf eV, semRootOf mV]
            bR = builtinValH 87 0 aC aR
            rR = semRootOf resV
            pre = machineStateD 3 0 bR emptyEnvRootM (h32 0x44) 0 1_000 50
            post = machineStateD 1 0 rR emptyEnvRootM (h32 0x44) 0 (1_000 + cpuDelta) (50 + memDelta)
            wit = builtinSuccessWitD 87 [bV, eV, mV] resV mat
            witH = blake (serialiseD wit)
            facts = semanticRootsOf aR aC rR bR [bV, eV, mV] resV
         in mkCoreTx
              []
              settleHash
              (coreBoundD pre post witH 5 31 3 facts)
              (coreBoundD pre post witH 5 31 4 facts)
              (continueRed (verifyArm 0 0 wit))

      mkSuccessMod1Tx b e m res cpuDelta memDelta =
        let bV = semIntV b
            eV = semIntV e
            mV = semIntV m
            resV = semIntV res
            mat = materialD [intNodeD m] [] [] [B (serialiseD (I m))]
            (aR, aC) = argsRoot [semRootOf bV, semRootOf eV, semRootOf mV]
            bR = builtinValH 87 0 aC aR
            rR = semRootOf resV
            pre = machineStateD 3 0 bR emptyEnvRootM (h32 0x44) 0 1_000 50
            post = machineStateD 1 0 rR emptyEnvRootM (h32 0x44) 0 (1_000 + cpuDelta) (50 + memDelta)
            wit = builtinSuccessWitD 87 [bV, eV, mV] resV mat
            witH = blake (serialiseD wit)
            facts = semanticRootsOf aR aC rR bR [bV, eV, mV] resV
         in mkCoreTx
              []
              settleHash
              (coreBoundD pre post witH 5 31 3 facts)
              (coreBoundD pre post witH 5 31 4 facts)
              (continueRed (verifyArm 0 0 wit))

      -- B1: e = -1, b = 6, m = 9, d = 3
      (c1, m1) = expModBudgetM 1 1 1
      gcdTx = mkFailTx 6 (-1) 9 3 c1 m1
      negBaseGcdTx = mkFailTx (-6) (-5) 9 3 c1 m1

      -- Large multi-word gcd failure testing z < x (+ cost/2) budget penalty
      bigB = 3 * ((2 :: Integer) ^ (256 :: Int))
      bigE = -((2 :: Integer) ^ (128 :: Int))
      bigM = 3 * ((2 :: Integer) ^ (64 :: Int))
      (bigC, bigMm) = expModBudgetM (integerMemoryModel bigB) (integerMemoryModel bigE) (integerMemoryModel bigM)
      bigGcdTx = mkFailTx bigB bigE bigM 3 bigC bigMm

      -- B2: Compacted success (2^10 mod 1000 = 24; 2^(-1) mod 9 = 5; 1-node m == 1 on >10KB b,e)
      succTx = mkSuccess3Tx 2 10 1000 24 c1 m1
      invTx = mkSuccess3Tx 2 (-1) 9 5 c1 m1
      hugeInt = (2 :: Integer) ^ (81920 :: Int)
      hugeMem = integerMemoryModel hugeInt
      (mod1C, mod1M) = expModBudgetM hugeMem hugeMem 1
      mod1Tx = mkSuccessMod1Tx hugeInt hugeInt 1 0 mod1C mod1M

      -- B3: Negatives
      expOutBound = (2 :: Integer) ^ (8191 :: Int)
      (oobC, oobM) = expModBudgetM (integerMemoryModel expOutBound) 1 1
      bV6 = semIntV 6
      eVm1 = semIntV (-1)
      mV9 = semIntV 9
      mat69 = gcdMaterialD [intNodeD 6, intNodeD (-1), intNodeD 9] [B (serialiseD (I 6)), B (serialiseD (I (-1))), B (serialiseD (I 9)), B (serialiseD (I 3))]
      mat69Tag0 = materialD [intNodeD 6, intNodeD (-1), intNodeD 9] [] [] [B (serialiseD (I 6)), B (serialiseD (I (-1))), B (serialiseD (I 9)), B (serialiseD (I 3))]
      (aR69, aC69) = argsRoot [semRootOf bV6, semRootOf eVm1, semRootOf mV9]
      pre69 = machineStateD 3 0 (builtinValH 87 0 aC69 aR69) emptyEnvRootM (h32 0x44) 0 1_000 50
      post69 = exactStateModel pre69 5 errorTermRootM emptyEnvRootM emptyContRootM 7 c1 m1
      wit69 = builtinFailureWitD 87 [bV6, eVm1, mV9] mat69
      witH69 = blake (serialiseD wit69)
      badModePre = machineStateD 1 0 (h32 0x11) emptyEnvRootM (h32 0x44) 0 1_000 50
      badModeExpTx =
        mkCoreTx
          []
          settleHash
          (coreBoundD badModePre post69 witH69 7 36 1 (Constr 0 []))
          (coreBoundD badModePre post69 witH69 7 36 2 (Constr 0 []))
          (continueRed (verifyArm 0 0 wit69))
      badGroupExpTx =
        mkCoreTx
          []
          settleHash
          (coreBoundD pre69 post69 witH69 5 36 1 (Constr 0 []))
          (coreBoundD pre69 post69 witH69 5 36 2 (Constr 0 []))
          (continueRed (verifyArm 0 0 wit69))
      badProgExpTx =
        mkCoreTx
          []
          settleHash
          (coreBoundD pre69 post69 witH69 7 36 2 (Constr 0 []))
          (coreBoundD pre69 post69 witH69 7 36 3 (Constr 0 []))
          (continueRed (verifyArm 0 0 wit69))
      cancelExpTx = gcdTx {redeemers = [(Spending ownRefV3, cancelRed)]}
      dupExpBase =
        mkCoreTxWithVal
          2_000_000
          2_000_000
          100_000
          []
          settleHash
          (OutputDatum (Datum (toBuiltin (stepDatumD (coreBoundD pre69 post69 witH69 7 36 1 (Constr 0 []))))))
          (OutputDatum (Datum (toBuiltin (stepDatumD (coreBoundD pre69 post69 witH69 7 36 2 (Constr 0 []))))))
          (continueRed (verifyArm 0 0 wit69))
   in [ portSpend expModTitle "B1: arm 36 gcd(6, 9) = 3 > 1 with e = -1 accepted under L1 cap" gcdTx True
      , portSpend expModTitle "B1: arm 36 negative base gcd(-6, 9) = 3 > 1 with e = -5 accepted" negBaseGcdTx True
      , portSpend expModTitle "B1: arm 36 multi-word gcd with z < x (+ cost/2) budget penalty accepted" bigGcdTx True
      , portSpend expModTitle "B2: arm 31 compacted 2^10 mod 1000 = 24 accepted" succTx True
      , portSpend expModTitle "B2: arm 31 compacted 2^(-1) mod 9 = 5 accepted" invTx True
      , portSpend expModTitle "B2: arm 31 1-node O(1) m == 1 on >10KB b & e = 0 accepted" mod1Tx True
      , portSpend expModTitle "B3 neg: arm 36 d = 1 rejected" (mkFailTx 6 (-1) 9 1 c1 m1) False
      , portSpend expModTitle "B3 neg: arm 36 d = 0 rejected" (mkFailTx 6 (-1) 9 0 c1 m1) False
      , portSpend expModTitle "B3 neg: arm 36 d = -3 rejected" (mkFailTx 6 (-1) 9 (-3) c1 m1) False
      , portSpend expModTitle "B3 neg: arm 36 d does not divide b (b=5, m=9, d=3) rejected" (mkFailTx 5 (-1) 9 3 c1 m1) False
      , portSpend expModTitle "B3 neg: arm 36 d does not divide m (b=6, m=10, d=3) rejected" (mkFailTx 6 (-1) 10 3 c1 m1) False
      , portSpend expModTitle "B3 neg: arm 36 e = 0 (non-negative exponent) rejected" (mkFailTx 6 0 9 3 c1 m1) False
      , portSpend expModTitle "B3 neg: arm 36 m = 1 (never fails) rejected" (mkFailTx 6 (-1) 1 3 c1 m1) False
      , portSpend expModTitle "B3 neg: arm 36 out-of-bound base 2^8191 rejected" (mkFailTx expOutBound (-1) 6 2 oobC oobM) False
      , portSpend expModTitle "B3 neg: arm 36 off-by-one failure CPU budget rejected" (mkFailTx 6 (-1) 9 3 (c1 - 1) m1) False
      , portSpend expModTitle "B3 neg: arm 31 wrong result (25 instead of 24) rejected" (mkSuccess3Tx 2 10 1000 25 c1 m1) False
      , portSpend expModTitle "B3 neg: arm 31 off-by-one success CPU budget rejected" (mkSuccess3Tx 2 10 1000 24 (c1 - 1) m1) False
      , portSpend expModTitle "B3 neg: arm 31 non-invertible 6^(-1) mod 9 rejected" (mkSuccess3Tx 6 (-1) 9 0 c1 m1) False
      , portSpend expModTitle "B3 neg: arm 31 1-node short-circuit with m = 2 rejected" (mkSuccessMod1Tx hugeInt hugeInt 2 0 mod1C mod1M) False
      , portSpend expModTitle "B3 neg: arm 36 legacy Constr 0 mat rejected (requires Constr 1 GCD mat)" (mkFailTxWithMat mat69Tag0 6 (-1) 9 c1 m1) False
      , portSpend expModTitle "B3 neg: wrong pre.mode rejected" badModeExpTx False
      , portSpend expModTitle "B3 neg: arm 36 with wrong group 5 rejected" badGroupExpTx False
      , portSpend expModTitle "B3 neg: arm 36 with wrong progress 2 rejected" badProgExpTx False
      , portSpend expModTitle "B3 neg: Cancel redeemer rejected" cancelExpTx False
      , portSpend expModTitle "B3 neg: D2 duplicate same-name sibling thread input rejected" (dupSiblingTxOf dupExpBase) False
      , portElseReject expModTitle ".else: minting purpose rejected" mintElseCtx
      , portElseReject expModTitle ".else: rewarding purpose rejected" rewardElseCtx
      ]

-- Shared CEK core frame helpers for E2E reachability tests ---------------------

e2eArmHashes16 :: [ByteString]
e2eArmHashes16 = [BS.replicate 28 (0xb0 + fromIntegral i) | i <- [0 .. 15 :: Int]]

e2eArmHashAt :: Int -> ScriptHash
e2eArmHashAt i = ScriptHash (toBuiltin (e2eArmHashes16 !! i))

e2eArmHopCounts16 :: [Integer]
e2eArmHopCounts16 = [1, 1, 1, 3, 3, 4, 3, 2, 3, 2, 2, 1, 2, 3, 2, 1]

e2eSemHashes19 :: [ByteString]
e2eSemHashes19 = [BS.replicate 28 (0xc0 + fromIntegral i) | i <- [0 .. 18 :: Int]]

e2eSemHashAt :: Int -> ScriptHash
e2eSemHashAt i = ScriptHash (toBuiltin (e2eSemHashes19 !! i))

e2eFailHashes8 :: [ByteString]
e2eFailHashes8 = [BS.replicate 28 (0xd1 + fromIntegral i) | i <- [0 .. 7 :: Int]]

e2eFailHashAt :: Int -> ScriptHash
e2eFailHashAt i = ScriptHash (toBuiltin (e2eFailHashes8 !! i))

e2eAwardHashBS :: ByteString
e2eAwardHashBS = BS.replicate 28 0xef

e2eAwardHash :: ScriptHash
e2eAwardHash = ScriptHash (toBuiltin e2eAwardHashBS)

e2eStepParams, e2eBudgetParams, e2eFailRootsParams, e2eSettleParams :: [Data]
e2eStepParams = [List (map B e2eArmHashes16), B threadPolicyBS]
e2eBudgetParams = [List (map B e2eSemHashes19), B threadPolicyBS]
e2eFailRootsParams = [List (map B e2eFailHashes8), B threadPolicyBS]
e2eSettleParams = [B e2eAwardHashBS, List (map I e2eArmHopCounts16), B threadPolicyBS]

mkE2eCekFrame ::
  RestM.MachineStateSpec ->
  RestM.MachineStateSpec ->
  Data ->
  Bool ->
  (Data, Data, Data, Data)
mkE2eCekFrame mPre mPost armWit isHaltError =
  let nt = NsM.mkNtTx 0 SF.baseBody
      shPlutusV3 = BS.replicate 28 0x32
      dummyLeaf = h32 0x71
      baseNc =
        (NsM.mkBaseNativeCtrl nt [BS.replicate 28 0x11])
          { VmW.ncPurposeCount = 2
          , VmW.ncPurposePeaks = VmW.buildPeaks [dummyLeaf, dummyLeaf]
          , VmW.ncExecutionCount = 2
          , VmW.ncExecutionPeaks = VmW.buildPeaks [dummyLeaf, dummyLeaf]
          , VmW.ncExecutionCursor = 2
          , VmW.ncLanguageBitmap = 3
          }
      coreSpec =
        VmW.CekWitnessSpec
          { VmW.ckNatCtrl = baseNc
          , VmW.ckCtxCtrl = ""
          , VmW.ckExecCur = 0
          , VmW.ckCompCpu = 1_000
          , VmW.ckCompMem = 500
          , VmW.ckActiveHash = RestM.hashMachineStateModel mPre
          , VmW.ckProgHash = shPlutusV3
          , VmW.ckCpuLim = 10_000_000_000
          , VmW.ckMemLim = 14_000_000
          , VmW.ckPurpKind = 0
          , VmW.ckPurpIdx = 1
          }
      coreW = VmW.encodeCekWitnessModel coreSpec
      preS = RestM.mkCekState nt phaseCek 30 coreW (1_000 + mPre.msCpu) (500 + mPre.msMem)
      postS =
        if isHaltError
          then RestM.mkCekRejectPost preS (Constr 41 [I 0, I 1]) (1_000 + mPost.msCpu) (500 + mPost.msMem)
          else
            let nextW = VmW.encodeCekWitnessModel (coreSpec {VmW.ckActiveHash = RestM.hashMachineStateModel mPost})
             in RestM.mkCekState nt phaseCek 31 nextW (1_000 + mPost.msCpu) (500 + mPost.msMem)
      preMD = RestM.machineStateD mPre
      postMD = RestM.machineStateD mPost
      stepD = Constr 0 [preMD, postMD, armWit]
      aux = Constr 12 [stepD]
      trans = VmW.transitionD coreW (RestM.cekStateD postS)
      resS = NsM.resolutionStateD (RestM.cekStateD preS) NsM.opHighOther (RestM.hashCekState postS)
      prepS = NsM.preparedStateD resS (NsM.hashOneStepEvidence trans aux)
   in (prepS, preMD, postMD, trans)

-- Suite C: Item 2 Trigger B end-to-end (120x G1 & 65x G2 full pipeline) --------

triggerBTests :: [TestTree]
triggerBTests =
  let g1Pts3 = [g1GenBS, g1ScaleGen 2, g1ScaleGen 3]
      g2Pts3 = [g2GenBS, g2ScaleGen 2, g2ScaleGen 3]
      pointMult i = toInteger ((i `mod` 3) + 1)

      runMsmPipeline :: Bool -> Int -> Int -> String -> TestTree
      runMsmPipeline isG1 totalN batchSize label = testCase label $ do
        let tag = if isG1 then 92 else 93
            ptsCycle = if isG1 then g1Pts3 else g2Pts3
            scaleGen = if isG1 then g1ScaleGen else g2ScaleGen
            scs = [1 .. toInteger totalN]
            pts = [ptsCycle !! (i `mod` 3) | i <- [0 .. totalN - 1]]
            partialSum c = sum [(toInteger i + 1) * pointMult i | i <- [0 .. c - 1]]
            resBs = scaleGen (partialSum totalN)
            (scV, scFull, scSufs, _) = semIntListV scs
            (ptV, ptFull, ptSufs) = semPtListV isG1 pts
            resV = if isG1 then semG1V resBs else semG2V resBs
            (aR, aC) = argsRoot [semRootOf scV, semRootOf ptV]
            bR = builtinValH tag 0 aC aR
            rR = semRootOf resV
            (bCpu, bMem) = msmBudgetM isG1 (toInteger totalN)
            mPre =
              RestM.MachineStateSpec
                { RestM.msMode = 3
                , RestM.msExecIdx = 0
                , RestM.msFocus = bR
                , RestM.msEnv = emptyEnvRootM
                , RestM.msCont = h32 0x22
                , RestM.msAux = 0
                , RestM.msCpu = 1_000
                , RestM.msMem = 50
                }
            mPost =
              RestM.MachineStateSpec
                { RestM.msMode = 1
                , RestM.msExecIdx = 0
                , RestM.msFocus = rR
                , RestM.msEnv = emptyEnvRootM
                , RestM.msCont = h32 0x22
                , RestM.msAux = 0
                , RestM.msCpu = 1_000 + bCpu
                , RestM.msMem = 50 + bMem
                }
            wit = builtinSuccessWitD tag [scV, ptV] resV noMaterialD
            witH = blake (serialiseD wit)
            (prepS, preMD, postMD, trans) = mkE2eCekFrame mPre mPost wit False
            mkB prog facts =
              RestM.coreBoundD
                RestM.CoreBoundSpec
                  { RestM.cbPrepared = prepS
                  , RestM.cbPre = preMD
                  , RestM.cbPost = postMD
                  , RestM.cbWitnessHash = witH
                  , RestM.cbArm = 31
                  , RestM.cbGroup = 5
                  , RestM.cbProgress = prog
                  , RestM.cbFacts = facts
                  }
            semArgsF = semanticArgsD aR aC bR [scV, ptV]
            semRootsF = semanticRootsOf aR aC rR bR [scV, ptV] resV
            semResH = ScriptHash (toBuiltin (BS.replicate 28 0xc9))
            budgetH = ScriptHash (toBuiltin (BS.replicate 28 0xca))

            assertHop title hopName ps tx = do
              let script = case Map.lookup (title <> ".spend") preprodScripts of
                    Just s -> s
                    Nothing -> error ("triggerB: missing " <> show title)
                  ctx = spendingContext tx ownRefV3
                  (res, ExBudget cpu mem) = evaluated script (ps <> [toData ctx])
                  accepted = case res of
                    Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> True
                    _ -> False
              assertBool (label <> " [" <> hopName <> "] rejected") accepted
              assertBool
                (label <> " [" <> hopName <> "] CPU > 10B: " <> show (units cpu))
                (units cpu <= 10_000_000_000)
              assertBool
                (label <> " [" <> hopName <> "] MEM > 14M: " <> show (units mem))
                (units mem <= 14_000_000)

        -- Hop 0: cek_core_step_semantic_v1 (mode 3, arm 31 -> group 5)
        assertHop
          "fraud_proofs/validation_trace/cek_core_step_semantic_v1.main"
          "step_semantic"
          e2eStepParams
          (mkCoreTx [] (e2eArmHashAt 5) prepS (mkB 0 (Constr 0 [])) (continueRed (RestM.verifyCoreStepActionD 0 0 trans (Constr 0 [preMD, postMD, wit]))))

        -- Hop 1: cek_core_builtin_roots (progress 0 -> 1)
        assertHop
          "fraud_proofs/validation_trace/cek_core_builtin_roots.main"
          "builtin_roots"
          [B (BS.replicate 28 0xc9), B threadPolicyBS]
          (mkCoreTx [] semResH (mkB 0 (Constr 0 [])) (mkB 1 semArgsF) (continueRed (verifyArm 0 0 wit)))

        -- Hop 2: cek_core_semantic_result (progress 1 -> 2)
        assertHop
          "fraud_proofs/validation_trace/cek_core_semantic_result.main"
          "semantic_result"
          [B (BS.replicate 28 0xca), B threadPolicyBS]
          (mkCoreTx [] budgetH (mkB 1 semArgsF) (mkB 2 semRootsF) (continueRed (verifyArm 0 0 wit)))

        -- Hop 3: cek_core_builtin_budget (progress 2 -> 3, defers budget -> slot 13)
        assertHop
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "builtin_budget"
          e2eBudgetParams
          (mkCoreTx [] (e2eSemHashAt 13) (mkB 2 semRootsF) (mkB 3 semRootsF) (continueRed (verifyArm 0 0 wit)))

        -- Hops 4..: multi-hop cek_core_staged_msm_loop across all totalN pairs
        let runLoop cur =
              let nextCur = min totalN (cur + batchSize)
                  isFirst = cur == 0
                  isLast = nextCur == totalN
                  startOpt = if isFirst then msmStartD scFull ptFull else noneD
                  scBatch = take (nextCur - cur) (drop cur scs)
                  ptBatch = take (nextCur - cur) (drop cur pts)
                  hop = msmSuccessHopD startOpt scBatch (scSufs !! nextCur) ptBatch (ptSufs !! nextCur)
                  inFacts =
                    if isFirst
                      then semRootsF
                      else loopFactsD semRootsF (toInteger cur) (msmStateD (scSufs !! cur) (ptSufs !! cur) (scaleGen (partialSum cur)) (toInteger totalN))
                  (outHash, outProg, outFacts) =
                    if isLast
                      then (settleHash, 4, semRootsF)
                      else (inHash, 3, loopFactsD semRootsF (toInteger nextCur) (msmStateD (scSufs !! nextCur) (ptSufs !! nextCur) (scaleGen (partialSum nextCur)) (toInteger totalN)))
                  tx = mkCoreTx [] outHash (mkB 3 inFacts) (mkB outProg outFacts) (continueRed (msmHopAct 0 0 wit (toInteger nextCur) hop))
               in do
                    assertHop msmTitle ("msm_loop[" <> show cur <> ".." <> show nextCur <> "]") params2 tx
                    if isLast then pure () else runLoop nextCur
        runLoop 0

        -- Final hop: cek_core_settle (group 5, progress 4 == armHopCounts[5] -> awardHash)
        assertHop
          "fraud_proofs/validation_trace/cek_core_settle.main"
          "core_settle"
          e2eSettleParams
          (mkCoreTx [] e2eAwardHash (mkB 4 semRootsF) NsM.winningStateD (continueRed (RestM.settleActionD 0 0 trans wit)))
   in [ runMsmPipeline True 120 8 "Trigger B E2E: 120x G1 MSM (~6.2 KB, 15 hops) completes step -> roots -> result -> budget -> msm_loop -> settle"
      , runMsmPipeline False 65 4 "Trigger B E2E: 65x G2 MSM (~6.8 KB, 17 hops) completes step -> roots -> result -> budget -> msm_loop -> settle"
      ]

-- Suite D: Arm 36 failure reachability (failure_roots slots 3 & 7 -> loop -> settle)

failureReachabilityTests :: [TestTree]
failureReachabilityTests =
  let -- 1. G1 MSM out-of-bound scalar (slot 3 -> cek_core_staged_msm_loop -> cek_core_settle)
      blsBadScalar = (2 :: Integer) ^ (4095 :: Int)
      (fScV, fScFull, _, fLinks) = semIntListV [1, blsBadScalar]
      (fPtV, _, _) = semPtListV True [g1GenBS]
      (fCpu, fMem) = msmBudgetM True 2
      (fAR, fAC) = argsRoot [semRootOf fScV, semRootOf fPtV]
      fPreM = RestM.MachineStateSpec 3 0 (builtinValH 92 0 fAC fAR) emptyEnvRootM (h32 0x33) 0 1_000 50
      fPostM = RestM.MachineStateSpec 5 0 errorTermRootM emptyEnvRootM emptyContRootM 7 (1_000 + fCpu) (50 + fMem)
      fWit = builtinFailureWitD 92 [fScV, fPtV] noMaterialD
      fWitH = blake (serialiseD fWit)
      (fPrep, fPreD, fPostD, fTrans) = mkE2eCekFrame fPreM fPostM fWit True
      mkFB prog = RestM.coreBoundD (RestM.CoreBoundSpec fPrep fPreD fPostD fWitH 36 7 prog (Constr 0 []))
      fHop = msmFailHopD (msmFailStartD fScFull) [firstItem fLinks] (msmBadTargetD (fLinks !! 1) (intNodeD blsBadScalar) (Constr 0 [B (serialiseD (I blsBadScalar))]))

      -- 2. expModInteger gcd(6, 9) = 3 > 1 (slot 7 -> cek_core_staged_expmod_gcd -> cek_core_settle)
      (eCpu, eMem) = expModBudgetM 1 1 1
      bV = semIntV 6
      eV = semIntV (-1)
      mV = semIntV 9
      gcdMat = Constr 1 [List [intNodeD 6, intNodeD (-1), intNodeD 9], List [], List [], List [B (serialiseD (I 6)), B (serialiseD (I (-1))), B (serialiseD (I 9)), B (serialiseD (I 3))]]
      (eAR, eAC) = argsRoot [semRootOf bV, semRootOf eV, semRootOf mV]
      ePreM = RestM.MachineStateSpec 3 0 (builtinValH 87 0 eAC eAR) emptyEnvRootM (h32 0x44) 0 1_000 50
      ePostM = RestM.MachineStateSpec 5 0 errorTermRootM emptyEnvRootM emptyContRootM 7 (1_000 + eCpu) (50 + eMem)
      eWit = builtinFailureWitD 87 [bV, eV, mV] gcdMat
      eWitH = blake (serialiseD eWit)
      (ePrep, ePreD, ePostD, eTrans) = mkE2eCekFrame ePreM ePostM eWit True
      mkEB prog = RestM.coreBoundD (RestM.CoreBoundSpec ePrep ePreD ePostD eWitH 36 7 prog (Constr 0 []))
   in [ portSpendWith
          "fraud_proofs/validation_trace/cek_core_step_semantic_v1.main"
          "MSM arm 36 E2E hop 0: step_semantic routes group 7 -> failure_roots"
          e2eStepParams
          (mkCoreTx [] (e2eArmHashAt 7) fPrep (mkFB 0) (continueRed (RestM.verifyCoreStepActionD 0 0 fTrans (Constr 0 [fPreD, fPostD, fWit]))))
          True
      , portSpendWith
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "MSM arm 36 E2E hop 1: failure_roots routes tag 92 -> slot 3 (msm_loop)"
          e2eFailRootsParams
          (mkCoreTx [] (e2eFailHashAt 3) (mkFB 0) (mkFB 1) (continueRed (verifyArm 0 0 fWit)))
          True
      , portSpendWith
          msmTitle
          "MSM arm 36 E2E hop 2: msm_loop verifies 2^4095 failure -> settle"
          params2
          (mkCoreTx [] settleHash (mkFB 1) (mkFB 2) (continueRed (msmHopAct 0 0 fWit 2 fHop)))
          True
      , portSpendWith
          "fraud_proofs/validation_trace/cek_core_settle.main"
          "MSM arm 36 E2E hop 3: core_settle settles group 7 progress 2 -> award"
          e2eSettleParams
          (mkCoreTx [] e2eAwardHash (mkFB 2) NsM.winningStateD (continueRed (RestM.settleActionD 0 0 fTrans fWit)))
          True
      , portSpendWith
          "fraud_proofs/validation_trace/cek_core_step_semantic_v1.main"
          "expMod gcd arm 36 E2E hop 0: step_semantic routes group 7 -> failure_roots"
          e2eStepParams
          (mkCoreTx [] (e2eArmHashAt 7) ePrep (mkEB 0) (continueRed (RestM.verifyCoreStepActionD 0 0 eTrans (Constr 0 [ePreD, ePostD, eWit]))))
          True
      , portSpendWith
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "expMod gcd arm 36 E2E hop 1: failure_roots routes tag 87 Constr 1 -> slot 7 (expmod_gcd)"
          e2eFailRootsParams
          (mkCoreTx [] (e2eFailHashAt 7) (mkEB 0) (mkEB 1) (continueRed (verifyArm 0 0 eWit)))
          True
      , portSpendWith
          expModTitle
          "expMod gcd arm 36 E2E hop 2: expmod_gcd verifies gcd(6, 9) = 3 -> settle"
          params2
          (mkCoreTx [] settleHash (mkEB 1) (mkEB 2) (continueRed (verifyArm 0 0 eWit)))
          True
      , portSpendWith
          "fraud_proofs/validation_trace/cek_core_settle.main"
          "expMod gcd arm 36 E2E hop 3: core_settle settles group 7 progress 2 -> award"
          e2eSettleParams
          (mkCoreTx [] e2eAwardHash (mkEB 2) NsM.winningStateD (continueRed (RestM.settleActionD 0 0 eTrans eWit)))
          True
      ]
