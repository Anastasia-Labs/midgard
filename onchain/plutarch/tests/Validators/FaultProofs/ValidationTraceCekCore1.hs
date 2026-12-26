{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential tests for Batch 1 of the @validation_trace/cek_core_*@
validators (@P148 + P149 + P150 + P160@ — 21 validators, 42 @.spend@/@.else@
handlers):

* P148 (4): @cek_core_arm_{case_constant,compute,machine,map_conversion}.main@
* P149 (10): @cek_core_semantic_{failure_material,choose,data_construct,data_misc,data_scalar,list_construct,list_select,pair,result,failure_roots}.main@
* P150 (1): @cek_core_semantic_serialise_loop.main@
* P160 (6): @cek_core_staged_{bytes,conversion,failure,integer,product,write_bits_loop}.main@
-}
module Validators.FaultProofs.ValidationTraceCekCore1 (tests) where

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusLedgerApi.V3 (
  Credential (ScriptCredential),
  Data (..),
  ScriptHash (..),
  ScriptPurpose (Minting, Rewarding, Spending),
  TxInInfo (..),
  toBuiltin,
  toData,
 )
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, evaluated, preprodScripts, units)
import Testing.Tx (Tx (..), emptyTx, mintingContext, rewardingContext, spendingContext)
import Validators.FaultProofs.ValidationTraceCekCore1Model

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "P148+P149+P150+P160 validation_trace CEK core validators (21 validators)"
    [ testGroup "P148 cek_core_arm_* (4)" (armTests ledger)
    , testGroup "P149+P150 cek_core_semantic_* (10 Aiken-differential)" (semanticTests ledger)
    , testGroup "P149 cek_core_semantic_failure_roots (2-param 8-slot dispatch)" failureRootsV2Tests
    , testGroup "P160 cek_core_staged_* (6)" (stagedTests ledger)
    , testGroup "O(1) semantic builtin & failure routes (Plutarch extensions)" semanticExtensionTests
    ]

params2 :: [Data]
params2 = [B settleHashBS, B threadPolicyBS]

failHashes8 :: [BS.ByteString]
failHashes8 = [BS.replicate 28 (0xd1 + fromIntegral i) | i <- [0 .. 7 :: Int]]

failHashAt :: Int -> ScriptHash
failHashAt i = ScriptHash (toBuiltin (failHashes8 !! i))

params2FailureRoots :: [Data]
params2FailureRoots = [List (map B failHashes8), B threadPolicyBS]

-- P148: cek_core_arm_* (4 validators) ------------------------------------------

armTests :: Ledger -> [TestTree]
armTests ledger =
  let h01 = h32 1
      h02 = h32 2
      h03 = h32 3

      -- 1. cek_core_arm_case_constant (group 11, arm 41)
      brTail = seqHash h02 emptySeq 1
      brRoot = seqHash h01 brTail 2
      caseFrame2 = caseContH 2 brRoot emptyEnvRootM emptyContRootM
      selectWork0 = caseSelectContH emptyEnvRootM emptyContRootM 0
      boolTrueScrut = boolV True
      boolTrueRoot = inlineConstRoot TBool (boolD True)
      ccPre = machineStateD 1 0 boolTrueRoot emptyEnvRootM caseFrame2 0 100 100
      ccPost = machineStateD 6 0 brRoot emptySeq selectWork0 1 100 100
      ccWit = Constr 41 [boolTrueScrut, noMaterialD, I 2, B brRoot, B emptyEnvRootM, B emptyContRootM]
      ccBoundIn = coreBoundD ccPre ccPost (blake (serialiseD ccWit)) 11 41 0 (Constr 0 [])
      ccBoundOut = coreBoundD ccPre ccPost (blake (serialiseD ccWit)) 11 41 1 (Constr 0 [])
      ccRed = continueRed (verifyArm 0 0 ccWit)
      ccBadPost = machineStateD 6 0 brRoot emptySeq selectWork0 0 100 100
      ccBadIn = coreBoundD ccPre ccBadPost (blake (serialiseD ccWit)) 11 41 0 (Constr 0 [])
      ccBadOut = coreBoundD ccPre ccBadPost (blake (serialiseD ccWit)) 11 41 1 (Constr 0 [])

      -- 2. cek_core_arm_compute (group 0, arm 0/1/40)
      env1 = envNodeH h01 emptyEnvRootM 1
      compPre = machineStateD 0 0 (varTermH 1) env1 emptyContRootM 0 100 100
      compPost = machineStateD 2 0 env1 env1 emptyContRootM 0 16100 200
      compWit = Constr 0 [I 1]
      compBoundIn = coreBoundD compPre compPost (blake (serialiseD compWit)) 0 0 0 (Constr 0 [])
      compBoundOut = coreBoundD compPre compPost (blake (serialiseD compWit)) 0 0 1 (Constr 0 [])
      compRed = continueRed (verifyArm 0 0 compWit)
      -- Second valid compute arm: ComputeConstant (tag 1)
      comp2Pre = machineStateD 0 0 (constTermH h02) env1 emptyContRootM 0 100 100
      comp2Post = machineStateD 1 0 h02 emptyEnvRootM emptyContRootM 0 16100 200
      comp2Wit = Constr 1 [B h02]
      comp2In = coreBoundD comp2Pre comp2Post (blake (serialiseD comp2Wit)) 0 1 0 (Constr 0 [])
      comp2Out = coreBoundD comp2Pre comp2Post (blake (serialiseD comp2Wit)) 0 1 1 (Constr 0 [])
      -- Reject: wrong pre.mode (mode_return instead of mode_compute)
      compBadPre = machineStateD 1 0 (varTermH 1) env1 emptyContRootM 0 100 100
      compBadIn = coreBoundD compBadPre compPost (blake (serialiseD compWit)) 0 0 0 (Constr 0 [])
      compBadOut = coreBoundD compBadPre compPost (blake (serialiseD compWit)) 0 0 1 (Constr 0 [])

      -- 3. cek_core_arm_machine (group 1: lookup / return / case_select / case_apply)
      -- Lookup (mode 2, arm 11: LookupFound)
      lkpPre = machineStateD 2 0 env1 env1 emptyContRootM 0 100 100
      lkpPost = machineStateD 1 0 h01 emptyEnvRootM emptyContRootM 0 100 100
      lkpWit = Constr 11 [B h01, B emptyEnvRootM, I 1]
      lkpBoundIn = coreBoundD lkpPre lkpPost (blake (serialiseD lkpWit)) 1 11 0 (Constr 0 [])
      lkpBoundOut = coreBoundD lkpPre lkpPost (blake (serialiseD lkpWit)) 1 11 1 (Constr 0 [])
      lkpRed = continueRed (verifyArm 0 0 lkpWit)
      -- Return (mode 1, arm 14: ReturnApplyArgument)
      lamR = lambdaValH h01 emptyEnvRootM
      term02 = constTermH h02
      retPre = machineStateD 1 0 lamR emptyEnvRootM (applyArgContH term02 emptyEnvRootM emptyContRootM) 0 32100 300
      retPost = machineStateD 0 0 term02 emptyEnvRootM (applyFnContH lamR emptyContRootM) 0 32100 300
      retWit = Constr 14 [B term02, B emptyEnvRootM, B emptyContRootM]
      retIn = coreBoundD retPre retPost (blake (serialiseD retWit)) 1 14 0 (Constr 0 [])
      retOut = coreBoundD retPre retPost (blake (serialiseD retWit)) 1 14 1 (Constr 0 [])
      -- CaseSelect (mode 6, arm 28: CaseSelectBranch with 0 args -> mode_compute)
      cs0Pre = machineStateD 6 0 brRoot emptySeq selectWork0 0 100 100
      cs0Post = machineStateD 0 0 h01 emptyEnvRootM emptyContRootM 0 100 100
      cs0Wit = Constr 28 [B h01, B brTail, I 2, B emptyEnvRootM, B emptyContRootM, I 0]
      cs0In = coreBoundD cs0Pre cs0Post (blake (serialiseD cs0Wit)) 1 28 0 (Constr 0 [])
      cs0Out = coreBoundD cs0Pre cs0Post (blake (serialiseD cs0Wit)) 1 28 1 (Constr 0 [])
      -- CaseApply (mode 7, arm 29: ApplyCaseValue len 1 -> mode_compute)
      valTail = seqHash h01 emptySeq 1
      appliedLast = applyValContH h02 emptyContRootM
      caseApplyWork1 = caseApplyContH emptyEnvRootM appliedLast
      finalCaseCont = applyValContH h01 appliedLast
      caPre = machineStateD 7 0 valTail h02 caseApplyWork1 1 16100 200
      caPost = machineStateD 0 0 h02 emptyEnvRootM finalCaseCont 0 16100 200
      caWit = Constr 29 [B h01, B emptySeq, I 1, B emptyEnvRootM, B appliedLast]
      caIn = coreBoundD caPre caPost (blake (serialiseD caWit)) 1 29 0 (Constr 0 [])
      caOut = coreBoundD caPre caPost (blake (serialiseD caWit)) 1 29 1 (Constr 0 [])
      -- Reject: unsupported mode_compute (mode 0) in arm_machine
      machBadPre = machineStateD 0 0 env1 env1 emptyContRootM 0 100 100
      machBadIn = coreBoundD machBadPre lkpPost (blake (serialiseD lkpWit)) 1 11 0 (Constr 0 [])
      machBadOut = coreBoundD machBadPre lkpPost (blake (serialiseD lkpWit)) 1 11 1 (Constr 0 [])

      -- 4. cek_core_arm_map_conversion (group 2, mode 8, arm 35: FinishBuiltinMapConversion)
      ctrl38Done = controlD 38 h03 emptyDataListRootM 0 0 0 emptyDataPairHash 0 0 0 111 222
      ctrl38DoneH = hashControlModel 38 h03 emptyDataListRootM 0 0 0 emptyDataPairHash 0 0 0 111 222
      mcPre = machineStateD 8 0 ctrl38DoneH emptyEnvRootM emptyContRootM 0 100 100
      mcPost = machineStateD 1 0 h03 emptyEnvRootM emptyContRootM 0 211 322
      mcWit = Constr 35 [ctrl38Done]
      mcBoundIn = coreBoundD mcPre mcPost (blake (serialiseD mcWit)) 2 35 0 (Constr 0 [])
      mcBoundOut = coreBoundD mcPre mcPost (blake (serialiseD mcWit)) 2 35 1 (Constr 0 [])
      mcRed = continueRed (verifyArm 0 0 mcWit)
      mcBadPre = machineStateD 3 0 ctrl38DoneH emptyEnvRootM emptyContRootM 0 100 100
      mcBadIn = coreBoundD mcBadPre mcPost (blake (serialiseD mcWit)) 2 35 0 (Constr 0 [])
      mcBadOut = coreBoundD mcBadPre mcPost (blake (serialiseD mcWit)) 2 35 1 (Constr 0 [])
   in [ cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_arm_case_constant.main"
          params2
          (CoreScenario [] settleHash ccBoundIn ccBoundOut ccRed False)
          [ Case "wrong post branch tag rejected" params2 (spendingContext (mkCoreTx [] settleHash ccBadIn ccBadOut ccRed) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_arm_compute.main"
          params2
          (CoreScenario [] settleHash compBoundIn compBoundOut compRed True)
          [ Case "ComputeConstant arm accepted" params2 (spendingContext (mkCoreTx [] settleHash comp2In comp2Out (continueRed (verifyArm 0 0 comp2Wit))) ownRefV3) Accept
          , Case "wrong pre.mode rejected" params2 (spendingContext (mkCoreTx [] settleHash compBadIn compBadOut compRed) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_arm_machine.main"
          params2
          (CoreScenario [] settleHash lkpBoundIn lkpBoundOut lkpRed True)
          [ Case "ReturnApplyArgument arm accepted" params2 (spendingContext (mkCoreTx [] settleHash retIn retOut (continueRed (verifyArm 0 0 retWit))) ownRefV3) Accept
          , Case "CaseSelectBranch (0 args) accepted" params2 (spendingContext (mkCoreTx [] settleHash cs0In cs0Out (continueRed (verifyArm 0 0 cs0Wit))) ownRefV3) Accept
          , Case "ApplyCaseValue (len 1 -> Compute) accepted" params2 (spendingContext (mkCoreTx [] settleHash caIn caOut (continueRed (verifyArm 0 0 caWit))) ownRefV3) Accept
          , Case "unsupported pre.mode rejected" params2 (spendingContext (mkCoreTx [] settleHash machBadIn machBadOut lkpRed) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_arm_map_conversion.main"
          params2
          (CoreScenario [] settleHash mcBoundIn mcBoundOut mcRed True)
          [ Case "wrong pre.mode (not mode_semantic_builtin) rejected" params2 (spendingContext (mkCoreTx [] settleHash mcBadIn mcBadOut mcRed) ownRefV3) Reject
          ]
      ]

-- P149 + P150: cek_core_semantic_* (11 validators) -----------------------------

semanticTests :: Ledger -> [TestTree]
semanticTests ledger =
  let wideBs = BS.replicate 9000 0x2a
      wideBsSum = bytesSum 9000 (flatRootModel wideBs)
      wideBsNode = bytesNodeD wideBs
      wideDataListSeq = prependSeq wideBsSum emptyDataSeq
      wideDataListSum = listSum wideDataListSeq
      wideDataListV = semV (tyCbor (TList TData)) (sumToData wideDataListSum) (seqMem wideDataListSeq)
      wideDataListNode = listNodeD wideDataListSeq
      wideDataListLink = listLinkD wideBsSum emptyDataSeq

      -- Pair (B <9000B>, I 0)
      s0 = intSum 0
      n0 = intNodeD 0
      sq2 = prependSeq s0 emptyDataSeq
      l2 = listLinkD s0 emptyDataSeq
      sq1 = prependSeq wideBsSum sq2
      l1 = listLinkD wideBsSum sq2
      pSum = smallConstrSum 0 sq1
      pNode = smallConstrNodeD 0 sq1
      wpSrc = semV (tyCbor (TPair TData TData)) (sumToData pSum) (sumMem wideBsSum + sumMem s0)
      wpMat = materialD [pNode, wideBsNode, n0] [l1, l2] [] []

      -- Helper for group-5 progress-3 semantic_item arms
      mkSemItemSc tag args res mat =
        let wit = builtinSuccessWitD tag args res mat
            facts = semanticRootsD (h32 0x77) args res
            bIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD wit)) 5 31 3 facts
            bOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD wit)) 5 31 4 facts
         in CoreScenario [] settleHash bIn bOut (continueRed (verifyArm 0 0 wit)) True

      -- 5. cek_core_semantic_failure_material (group 7, progress 1)
      fmMat = materialD [wideBsNode] [] [] []
      fmWit = builtinFailureWitD 42 [semDataV wideBsSum] fmMat
      fmBoundIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD fmWit)) 7 36 1 (Constr 0 [])
      fmBoundOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD fmWit)) 7 36 2 (Constr 0 [])
      fmRed = continueRed (verifyArm 0 0 fmWit)
      -- Reject: unBData (tag 46) on BytesData does not fail!
      fmBadWit = builtinFailureWitD 46 [semDataV wideBsSum] fmMat
      fmBadIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD fmBadWit)) 7 36 1 (Constr 0 [])
      fmBadOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD fmBadWit)) 7 36 2 (Constr 0 [])

      -- 6. cek_core_semantic_choose (tag 36)
      branches = [intV 10, intV 20, intV 30, intV 40, intV 50]
      chooseSc = mkSemItemSc 36 (semDataV wideBsSum : branches) (intV 50) (materialD [wideBsNode] [] [] [])
      chooseBad = mkSemItemSc 36 (semDataV wideBsSum : branches) (intV 40) (materialD [wideBsNode] [] [] [])

      -- 7. cek_core_semantic_data_construct (tag 37 constrData / tag 42 unConstrData)
      smallConstrSq = prependSeq wideBsSum emptyDataSeq
      smallConstrS = smallConstrSum 3 smallConstrSq
      dcSc = mkSemItemSc 37 [intV 3, wideDataListV] (semDataV smallConstrS) (materialD [wideDataListNode] [wideDataListLink] [] [])
      dcBad = mkSemItemSc 37 [intV 4, wideDataListV] (semDataV smallConstrS) (materialD [wideDataListNode] [wideDataListLink] [] [])

      -- 8. cek_core_semantic_data_misc (tag 47 equalsData / 48 mkPairData / 49 mkNilData / 50 mkNilPairData)
      dmSc = mkSemItemSc 47 [semDataV wideBsSum, semDataV wideBsSum] (boolV True) noMaterialD
      dmBad = mkSemItemSc 47 [semDataV wideBsSum, semDataV wideBsSum] (boolV False) noMaterialD

      -- 9. cek_core_semantic_data_scalar (tag 39/40/41/44/45/46)
      dsSc = mkSemItemSc 41 [semBytesV wideBs] (semDataV wideBsSum) (materialD [wideBsNode] [] [] [])
      dsBad = mkSemItemSc 45 [semDataV wideBsSum] (semIntV 0) (materialD [wideBsNode] [] [] [])

      -- 10. cek_core_semantic_list_construct (tag 31/32/35)
      lcSc = mkSemItemSc 31 [wideDataListV, intV 1, intV 2] (intV 2) (materialD [wideDataListNode] [wideDataListLink] [] [])
      lcBad = mkSemItemSc 31 [wideDataListV, intV 1, intV 2] (intV 1) (materialD [wideDataListNode] [wideDataListLink] [] [])

      -- 11. cek_core_semantic_list_select (tag 33/34)
      lsSc = mkSemItemSc 33 [wideDataListV] (semDataV wideBsSum) (materialD [wideDataListNode, wideBsNode] [wideDataListLink] [] [])
      lsBad = mkSemItemSc 33 [wideDataListV] (semDataV s0) (materialD [wideDataListNode, wideBsNode] [wideDataListLink] [] [])

      -- 12. cek_core_semantic_pair (tag 29/30)
      pairSc = mkSemItemSc 29 [wpSrc] (semDataV wideBsSum) wpMat
      pairBad = mkSemItemSc 29 [wpSrc] (semDataV s0) wpMat

      -- 13. cek_core_semantic_result (group 5, progress 1 -> budget_script_hash)
      resArg = [intV 1]
      resRaw = intV 42
      resCompact = semIntV 42
      resRoot = semConstRoot (tyCbor TInt) (intSum 42) (sumMem (intSum 42) - 4)
      resWit = builtinSuccessWitD 0 resArg resRaw noMaterialD
      resPriorFacts = semanticArgsD (h32 0x11) 1 (h32 0x22) resArg
      resNextFacts = semanticRootsOf (h32 0x11) 1 resRoot (h32 0x22) resArg resCompact
      resBoundIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD resWit)) 5 31 1 resPriorFacts
      resBoundOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD resWit)) 5 31 2 resNextFacts
      resSc = CoreScenario [] settleHash resBoundIn resBoundOut (continueRed (verifyArm 0 0 resWit)) True
      -- Wrong next_facts: unswapped BuiltinRoots (builtin_root at field 2 instead of result_root)
      resWrongFacts = Constr 0 [Constr 0 [B (h32 0x11), I 1, B (h32 0x22), B resRoot], List resArg, resCompact]
      resWrongOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD resWit)) 5 31 2 resWrongFacts

      -- 14. cek_core_semantic_serialise_loop (P150, group 5, progress 3, SerialiseHop)
      serCbor = serialiseD (I 0)
      serStaging = stageOperands [serCbor]
      serRef = case stRefInputs serStaging of
        (_ : r : _) -> txInInfoOutRef r
        _ -> error "serRef"
      serFacts = semanticRootsD BS.empty [Constr 1 [B dataTypeCborM, dataSummaryModel (I 0), I 5]] (semanticBytesVal serCbor False)
      serWit = builtinSuccessWitD 51 [Constr 1 [B dataTypeCborM, dataSummaryModel (I 0), I 5]] (semanticBytesVal serCbor False) (Constr 0 [])
      serHop = serialiseHopD [serRef] [0] [] BS.empty
      serBoundIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD serWit)) 5 31 3 serFacts
      serBoundOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD serWit)) 5 31 4 serFacts
      serRed = continueRed (serialiseHopAct 0 0 serWit 16 serHop)
      serSc = CoreScenario (stRefInputs serStaging) settleHash serBoundIn serBoundOut serRed True
      -- Reject: non-canonical CBOR (1817)
      badSerStaging = stageOperands [hexBS "1817"]
      badSerRef = case stRefInputs badSerStaging of
        (_ : r : _) -> txInInfoOutRef r
        _ -> error "badSerRef"
      badSerHop = serialiseHopD [badSerRef] [0] [] BS.empty
      badSerRed = continueRed (serialiseHopAct 0 0 serWit 16 badSerHop)

      -- Helper to test a rejecting CoreScenario
      rejectSc sc' nm =
        Case nm params2 (spendingContext (mkCoreTx sc'.scRefInputs sc'.scOutHash sc'.scBoundIn sc'.scBoundOut sc'.scRedeemer) ownRefV3) Reject
   in [ cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          params2
          (CoreScenario [] settleHash fmBoundIn fmBoundOut fmRed True)
          [ Case "non-failing unBData on BytesData rejected" params2 (spendingContext (mkCoreTx [] settleHash fmBadIn fmBadOut (continueRed (verifyArm 0 0 fmBadWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_semantic_choose.main"
          params2
          chooseSc
          [rejectSc chooseBad "wrong selected branch rejected"]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_semantic_data_construct.main"
          params2
          dcSc
          [rejectSc dcBad "mismatched constr tag rejected"]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_semantic_data_misc.main"
          params2
          dmSc
          [rejectSc dmBad "wrong equalsData verdict rejected"]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_semantic_data_scalar.main"
          params2
          dsSc
          [rejectSc dsBad "mismatched scalar node type rejected"]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_semantic_list_construct.main"
          params2
          lcSc
          [rejectSc lcBad "wrong chooseList branch rejected"]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_semantic_list_select.main"
          params2
          lsSc
          [rejectSc lsBad "wrong headList result rejected"]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_semantic_pair.main"
          params2
          pairSc
          [rejectSc pairBad "wrong fstPair result rejected"]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_semantic_result.main"
          params2
          resSc
          [ Case "swapped BuiltinRoots fields rejected" params2 (spendingContext (mkCoreTx [] settleHash resBoundIn resWrongOut resSc.scRedeemer) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_semantic_serialise_loop.main"
          params2
          serSc
          [ Case "non-canonical CBOR (1817) rejected" params2 (spendingContext (mkCoreTx (stRefInputs badSerStaging) settleHash serBoundIn serBoundOut badSerRed) ownRefV3) Reject
          ]
      ]

-- P160: cek_core_staged_* (6 validators) ---------------------------------------

stagedTests :: Ledger -> [TestTree]
stagedTests ledger =
  let -- 16. cek_core_staged_bytes (group 5, progress 3)
      p9216 = patternBytes 9216 11
      stB = stageOperands [p9216]
      bArgs = [semanticBytesVal "head" False, semanticBytesVal p9216 False]
      bRes = semanticBytesVal ("head" <> p9216) False
      bMat = stagedMaterialD stB [inlineOp "head", stagedOp 0]
      bWit = builtinSuccessWitD 10 bArgs bRes bMat
      bFacts = semanticRootsD BS.empty bArgs bRes
      bIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD bWit)) 5 31 3 bFacts
      bOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD bWit)) 5 31 4 bFacts
      bSc = CoreScenario (stRefInputs stB) settleHash bIn bOut (continueRed (verifyArm 0 0 bWit)) True
      bBadRes = semanticBytesVal ("head" <> flipLastByte p9216) False
      bBadWit = builtinSuccessWitD 10 bArgs bBadRes bMat
      bBadFacts = semanticRootsD BS.empty bArgs bBadRes
      bBadIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD bBadWit)) 5 31 3 bBadFacts
      bBadOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD bBadWit)) 5 31 4 bBadFacts

      -- 17. cek_core_staged_conversion (group 5, progress 3)
      bs513 = BS.cons 0x5a (patternBytes 512 3)
      cArgs = [boolResultModel True, semanticBytesVal bs513 False]
      cRes = semanticIntVal (beToInt bs513)
      cMat = stagedMaterialD noStaging [inlineOp bs513]
      cWit = builtinSuccessWitD 74 cArgs cRes cMat
      cFacts = semanticRootsD BS.empty cArgs cRes
      cIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD cWit)) 5 31 3 cFacts
      cOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD cWit)) 5 31 4 cFacts
      cSc = CoreScenario [] settleHash cIn cOut (continueRed (verifyArm 0 0 cWit)) True
      cBadRes = semanticIntVal (beToInt bs513 + 1)
      cBadWit = builtinSuccessWitD 74 cArgs cBadRes cMat
      cBadFacts = semanticRootsD BS.empty cArgs cBadRes
      cBadIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD cBadWit)) 5 31 3 cBadFacts
      cBadOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD cBadWit)) 5 31 4 cBadFacts

      -- 18. cek_core_staged_failure (group 7, progress 1)
      -- Charged Ed25519 bad key 31B -> signatureBudgetModel 21 8192
      z31 = BS.replicate 31 0
      p65536 = patternBytes 65536 3
      z64 = BS.replicate 64 0
      sfArgs = [semanticBytesVal z31 False, semanticBytesVal p65536 False, semanticBytesVal z64 False]
      sfMat = stagedMaterialD noStaging [bytesLeafOp z31, bytesLeafOp p65536, bytesLeafOp z64]
      sfWit = builtinFailureWitD 21 sfArgs sfMat
      (sfCpu, sfMem) = case signatureBudgetModel 21 8192 of
        Constr 0 [I cp, I mm] -> (cp, mm)
        _ -> error "signatureBudgetModel"
      sfPost = exactStateModel preMachineStateD 5 errorTermRootM emptyEnvRootM emptyContRootM 7 sfCpu sfMem
      sfIn = coreBoundD preMachineStateD sfPost (blake (serialiseD sfWit)) 7 36 1 (Constr 0 [])
      sfOut = coreBoundD preMachineStateD sfPost (blake (serialiseD sfWit)) 7 36 2 (Constr 0 [])
      sfSc = CoreScenario [] settleHash sfIn sfOut (continueRed (verifyArm 0 0 sfWit)) True
      -- Wrong post budget (off by 1 CPU)
      sfBadPost = exactStateModel preMachineStateD 5 errorTermRootM emptyEnvRootM emptyContRootM 7 (sfCpu + 1) sfMem
      sfBadIn = coreBoundD preMachineStateD sfBadPost (blake (serialiseD sfWit)) 7 36 1 (Constr 0 [])
      sfBadOut = coreBoundD preMachineStateD sfBadPost (blake (serialiseD sfWit)) 7 36 2 (Constr 0 [])
      -- Uncharged over-bound bytes failure -> (0, 0)
      pastBytes = Constr 1 [B bytesTypeCborM, bytesDataSummaryModel 65537 (h32 0x99), I 8193]
      sf0Wit = builtinFailureWitD 10 [pastBytes, semanticBytesVal "x" False] (stagedMaterialD noStaging [])
      sf0Post = exactStateModel preMachineStateD 5 errorTermRootM emptyEnvRootM emptyContRootM 7 0 0
      sf0In = coreBoundD preMachineStateD sf0Post (blake (serialiseD sf0Wit)) 7 36 1 (Constr 0 [])
      sf0Out = coreBoundD preMachineStateD sf0Post (blake (serialiseD sf0Wit)) 7 36 2 (Constr 0 [])

      -- 19. cek_core_staged_integer (group 5, progress 3)
      intA = magnitudeInt 2048 1
      intB = magnitudeInt 1024 2
      intSumVal = intA + intB
      stI = stageOperands [serialiseD (I intA), serialiseD (I intB)]
      iArgs = [semanticIntVal intA, semanticIntVal intB]
      iRes = semanticIntVal intSumVal
      iMat = stagedMaterialD stI [stagedOp 0, stagedOp 1]
      iWit = builtinSuccessWitD 0 iArgs iRes iMat
      iFacts = semanticRootsD BS.empty iArgs iRes
      iIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD iWit)) 5 31 3 iFacts
      iOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD iWit)) 5 31 4 iFacts
      iSc = CoreScenario (stRefInputs stI) settleHash iIn iOut (continueRed (verifyArm 0 0 iWit)) True
      iBadRes = semanticIntVal (intSumVal + 1)
      iBadWit = builtinSuccessWitD 0 iArgs iBadRes iMat
      iBadFacts = semanticRootsD BS.empty iArgs iBadRes
      iBadIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD iBadWit)) 5 31 3 iBadFacts
      iBadOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD iBadWit)) 5 31 4 iBadFacts

      -- 20. cek_core_staged_product (group 5, progress 3, LoopRedeemer)
      pArgs = [semanticIntVal 7, semanticIntVal 3]
      pRes = semanticIntVal 21
      pMat = stagedMaterialD noStaging [inlineOp (serialiseD (I 7)), inlineOp (serialiseD (I 3)), inlineOp (serialiseD (I 21))]
      pWit = builtinSuccessWitD 2 pArgs pRes pMat
      pFacts = semanticRootsD BS.empty pArgs pRes
      pIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD pWit)) 5 31 3 pFacts
      pOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD pWit)) 5 31 4 pFacts
      pSc = CoreScenario [] settleHash pIn pOut (continueRed (loopArm 0 0 pWit 2)) True
      -- Multi-hop: hop 0 [0, 1) loops back to inHash with LoopFacts!
      pHop0Out = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD pWit)) 5 31 3 (loopFactsD pFacts 1 (productStateD 0 0 0 0))
      -- Reject: wrong product result 22
      pBadRes = semanticIntVal 22
      pBadMat = stagedMaterialD noStaging [inlineOp (serialiseD (I 7)), inlineOp (serialiseD (I 3)), inlineOp (serialiseD (I 22))]
      pBadWit = builtinSuccessWitD 2 pArgs pBadRes pBadMat
      pBadFacts = semanticRootsD BS.empty pArgs pBadRes
      pBadIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD pBadWit)) 5 31 3 pBadFacts
      pBadOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD pBadWit)) 5 31 4 pBadFacts

      -- 21. cek_core_staged_write_bits_loop (arm 31 group 5 progress 3 AND arm 36 group 7 progress 1!)
      -- Success arm 31: set bit 0 on "\x00" -> "\x01"
      wbInp = "\x00"
      wbOutBs = "\x01"
      wbIdxs = [0]
      wbTails = suffixesModel wbIdxs
      wbIdxV = indicesSemanticVal wbIdxs
      wbArgsS = [semanticBytesVal wbInp False, wbIdxV, boolResultModel True]
      wbResS = semanticBytesVal wbOutBs False
      wbResRoot = h32 0x55
      wbFactsS = semanticRootsD wbResRoot wbArgsS wbResS
      wbWitS = builtinSuccessWitD 80 wbArgsS wbResS (Constr 0 [])
      (wbCpu, wbMem) = case writeBitsBudgetModel 1 1 of
        Constr 0 [I cp, I mm] -> (cp, mm)
        _ -> error "writeBitsBudgetModel"
      wbPostS = exactStateModel preMachineStateD 1 wbResRoot emptyEnvRootM (BS.replicate 32 0x22) 0 wbCpu wbMem
      wbStartRoot = case head wbTails of Constr 0 (B r : _) -> r; _ -> error "wbStartRoot"
      wbHopS = writeBitsHopD (Just (writeBitsStartD wbInp 1 wbStartRoot)) wbIdxs (wbTails !! 1)
      wbInS = coreBoundD preMachineStateD wbPostS (blake (serialiseD wbWitS)) 5 31 3 wbFactsS
      wbOutS = coreBoundD preMachineStateD wbPostS (blake (serialiseD wbWitS)) 5 31 4 wbFactsS
      wbScS = CoreScenario [] settleHash wbInS wbOutS (continueRed (writeBitsHopAct 0 0 wbWitS 1 wbHopS)) True
      -- Failure arm 36: out-of-range index 8 on "\x00" (8 bits) -> halt error (0, 0)
      wbFailIdxs = [8]
      wbFailTails = suffixesModel wbFailIdxs
      wbFailStartRoot = case head wbFailTails of Constr 0 (B r : _) -> r; _ -> error "wbFailStartRoot"
      wbFailArgs = [semanticBytesVal wbInp False, indicesSemanticVal wbFailIdxs, boolResultModel True]
      wbFailWit = builtinFailureWitD 80 wbFailArgs (Constr 0 [])
      wbFailPost = exactStateModel preMachineStateD 5 errorTermRootM emptyEnvRootM emptyContRootM 7 0 0
      wbFailHop = writeBitsHopD (Just (writeBitsStartD wbInp 1 wbFailStartRoot)) wbFailIdxs (wbFailTails !! 1)
      wbInF = coreBoundD preMachineStateD wbFailPost (blake (serialiseD wbFailWit)) 7 36 1 (Constr 0 [])
      wbOutF = coreBoundD preMachineStateD wbFailPost (blake (serialiseD wbFailWit)) 7 36 2 (Constr 0 [])
      -- Reject: wrong pre.mode (mode_return instead of mode_builtin)
      wbBadPre = machineStateD 1 7 (BS.replicate 32 0x11) emptyEnvRootM (BS.replicate 32 0x22) 0 1000 50
      wbBadIn = coreBoundD wbBadPre wbPostS (blake (serialiseD wbWitS)) 5 31 3 wbFactsS
      wbBadOut = coreBoundD wbBadPre wbPostS (blake (serialiseD wbWitS)) 5 31 4 wbFactsS
   in [ cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_staged_bytes.main"
          params2
          bSc
          [ Case "tampered appendByteString result rejected" params2 (spendingContext (mkCoreTx (stRefInputs stB) settleHash bBadIn bBadOut (continueRed (verifyArm 0 0 bBadWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_staged_conversion.main"
          params2
          cSc
          [ Case "off-by-one byteStringToInteger rejected" params2 (spendingContext (mkCoreTx [] settleHash cBadIn cBadOut (continueRed (verifyArm 0 0 cBadWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_staged_failure.main"
          params2
          sfSc
          [ Case "uncharged over-bound bytes failure accepted" params2 (spendingContext (mkCoreTx [] settleHash sf0In sf0Out (continueRed (verifyArm 0 0 sf0Wit))) ownRefV3) Accept
          , Case "off-by-one post CPU budget rejected" params2 (spendingContext (mkCoreTx [] settleHash sfBadIn sfBadOut sfSc.scRedeemer) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_staged_integer.main"
          params2
          iSc
          [ Case "off-by-one addInteger result rejected" params2 (spendingContext (mkCoreTx (stRefInputs stI) settleHash iBadIn iBadOut (continueRed (verifyArm 0 0 iBadWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_staged_product.main"
          params2
          pSc
          [ Case "multi-hop product hop 0 loops back to own script with LoopFacts" params2 (spendingContext (mkCoreTx [] inHash pIn pHop0Out (continueRed (loopArm 0 0 pWit 1))) ownRefV3) Accept
          , Case "wrong product result rejected" params2 (spendingContext (mkCoreTx [] settleHash pBadIn pBadOut (continueRed (loopArm 0 0 pBadWit 2))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main"
          params2
          wbScS
          [ Case "failure arm 36 (out-of-range bit index) accepted" params2 (spendingContext (mkCoreTx [] settleHash wbInF wbOutF (continueRed (writeBitsHopAct 0 0 wbFailWit 1 wbFailHop))) ownRefV3) Accept
          , Case "wrong pre.mode (not mode_builtin) rejected" params2 (spendingContext (mkCoreTx [] settleHash wbBadIn wbBadOut wbScS.scRedeemer) ownRefV3) Reject
          ]
      ]

-- Direct Plutarch tests for 2-param failure_roots & O(1) semantic routes -------

defaultExpiryHash :: ScriptHash
defaultExpiryHash = ScriptHash (toBuiltin defaultExpiryHashBS)

portCase :: Text -> String -> [Data] -> Tx -> Bool -> TestTree
portCase title label ps tx expectAccept = testCase label $ do
  let script = case Map.lookup (title <> ".spend") preprodScripts of
        Just s -> s
        Nothing -> error ("portCase: missing " <> show title)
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

failureRootsV2Tests :: [TestTree]
failureRootsV2Tests =
  let title = "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
      valRootOf (Constr 0 [Constr 0 [B tc, B pc]]) =
        let p = deserialiseD pc
            s = case p of I n -> intSum n; _ -> error "valRootOf: non-int"
            m = case p of I n -> integerMemoryModel n; _ -> error "valRootOf: non-int"
         in constantHash (chunkRootModel tc) (sumRoot s) (sumCbor s) (sumRoot s) m
      valRootOf (Constr 1 [B tc, Constr 0 [B r, I cl, I _], I mem]) = constantHash (chunkRootModel tc) r cl r mem
      valRootOf other = error ("valRootOf: " <> show other)

      mkRouteTx outSlot tag args mat cpuDelta memDelta =
        let (ar, ac) = argsRoot (map valRootOf args)
            pre = machineStateD 3 0 (builtinValH tag 0 ac ar) emptyEnvRootM (h32 0x33) 0 100 100
            post = exactStateModel pre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 cpuDelta memDelta
            wit = builtinFailureWitD tag args mat
            bIn = coreBoundD pre post (blake (serialiseD wit)) 7 36 0 (Constr 0 [])
            bOut = coreBoundD pre post (blake (serialiseD wit)) 7 36 1 (Constr 0 [])
         in mkCoreTx [] (failHashAt outSlot) bIn bOut (continueRed (verifyArm 0 0 wit))

      wideBs = BS.replicate 9000 0x2a
      wideBsSum = bytesSum 9000 (flatRootModel wideBs)
      fmMat = materialD [bytesNodeD wideBs] [] [] []
      wbSmallInp = semanticBytesVal (BS.replicate 4 0x00) False
      wbBigInp = semanticBytesVal (BS.replicate 4097 0x00) False
      wbIdxVal = indicesSemanticVal [32]
      wbBitVal = boolResultModel True
      (emptyMapS, _, _) = mapSumAndNode []
      valEmptyV = semV "\x9f\x0d\xff" (sumToData emptyMapS) 0
      arrEmptyV = semV "\x9f\x0c\x00\xff" (sumToData (listSum emptyDataSeq)) 0
      listEmptyV = semV "\x9f\x05\x00\xff" (sumToData (listSum emptyDataSeq)) 0
      gcdMat = Constr 1 [List [intNodeD 6, intNodeD (-1), intNodeD 9], List [], List [], List [B (serialiseD (I 6)), B (serialiseD (I (-1))), B (serialiseD (I 9)), B (serialiseD (I 3))]]
      badTag2Mat = Constr 2 [List [], List [], List [], List []]

      -- rTag == 0 expiry release tx (with and without thread_expiry_v1 withdrawal)
      expiryBaseTx =
        let t = mkRouteTx 0 42 [semDataV wideBsSum] fmMat 0 0
         in t {redeemers = [(Spending ownRefV3, Constr 0 [])]}
      expiryCred = ScriptCredential defaultExpiryHash
      expiryOkTx =
        expiryBaseTx
          { withdrawals = [(expiryCred, 0)]
          , redeemers = [(Spending ownRefV3, Constr 0 []), (Rewarding expiryCred, Constr 0 [])]
          }

      elseReject label ctx = testCase label $ do
        let script = case Map.lookup (title <> ".else") preprodScripts of
              Just s -> s
              Nothing -> error "missing failure_roots .else"
            (res, _) = evaluated script (params2FailureRoots <> [toData ctx])
            accepted = case res of
              Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> True
              _ -> False
        assertBool ("expected .else reject on " <> label) (not accepted)
      mintTx = emptyTx {mint = [(threadPolicyCs, tokName, 1)], redeemers = [(Minting threadPolicyCs, cancelRed)]}
      rewardTx = emptyTx {withdrawals = [(ScriptCredential inHash, 0)], redeemers = [(Rewarding (ScriptCredential inHash), cancelRed)]}
   in [ portCase title "slot 0: Data builtin (42) routes to failure_material with (0, 0)" params2FailureRoots (mkRouteTx 0 42 [semDataV wideBsSum] fmMat 0 0) True
      , portCase title "slot 0 neg: Data builtin (42) with non-zero post CPU rejected" params2FailureRoots (mkRouteTx 0 42 [semDataV wideBsSum] fmMat 1 0) False
      , portCase title "slot 1: classic staged builtin (3 divideInteger) defers budget & routes to staged_failure" params2FailureRoots (mkRouteTx 1 3 [intV 1, intV 0] noMaterialD 999999 1) True
      , portCase title "slot 1: writeBits (80) > 512 words routes to staged_failure" params2FailureRoots (mkRouteTx 1 80 [wbBigInp, wbIdxVal, wbBitVal] noMaterialD 999999 1) True
      , portCase title "slot 2: writeBits (80) <= 512 words routes to write_bits_loop" params2FailureRoots (mkRouteTx 2 80 [wbSmallInp, wbIdxVal, wbBitVal] noMaterialD 999999 1) True
      , portCase title "slot 2 neg: writeBits (80) <= 512 routed to slot 1 rejected" params2FailureRoots (mkRouteTx 1 80 [wbSmallInp, wbIdxVal, wbBitVal] noMaterialD 999999 1) False
      , portCase title "slot 3: G1_multiScalarMul (92) routes to staged_msm_loop" params2FailureRoots (mkRouteTx 3 92 [listEmptyV, listEmptyV] noMaterialD 12345 18) True
      , portCase title "slot 3: G2_multiScalarMul (93) routes to staged_msm_loop" params2FailureRoots (mkRouteTx 3 93 [listEmptyV, listEmptyV] noMaterialD 12345 36) True
      , portCase title "slot 4: indexArray (91) routes to staged_pv11_seq_loop" params2FailureRoots (mkRouteTx 4 91 [arrEmptyV, semIntV 0] noMaterialD 232010 32) True
      , portCase title "slot 5: insertCoin (94) routes to staged_pv11_value_coin_loop" params2FailureRoots (mkRouteTx 5 94 [semBytesV "", semBytesV "", semIntV 1, valEmptyV] noMaterialD 12345 45) True
      , portCase title "slot 5: scaleValue (100) routes to staged_pv11_value_coin_loop" params2FailureRoots (mkRouteTx 5 100 [semIntV 2, valEmptyV] noMaterialD 12345 12) True
      , portCase title "slot 6: unionValue (96) routes to staged_pv11_value_map_loop" params2FailureRoots (mkRouteTx 6 96 [valEmptyV, valEmptyV] noMaterialD 12345 24) True
      , portCase title "slot 6: valueContains (97) routes to staged_pv11_value_map_loop" params2FailureRoots (mkRouteTx 6 97 [valEmptyV, valEmptyV] noMaterialD 12345 1) True
      , portCase title "slot 6: unValueData (99) routes to staged_pv11_value_map_loop" params2FailureRoots (mkRouteTx 6 99 [semDataV emptyMapS] noMaterialD 12345 1) True
      , portCase title "slot 7: expModInteger (87) with Constr 1 GCD mat defers budget & routes to staged_expmod_gcd" params2FailureRoots (mkRouteTx 7 87 [semIntV 6, semIntV (-1), semIntV 9] gcdMat 999999 1) True
      , portCase title "neg: expModInteger (87) with Constr 2 invalid mat rejected" params2FailureRoots (mkRouteTx 7 87 [semIntV 6, semIntV (-1), semIntV 9] badTag2Mat 999999 1) False
      , portCase title "neg: total PV11 dropList (88) rejected on arm 36" params2FailureRoots (mkRouteTx 4 88 [semIntV 0, listEmptyV] noMaterialD 0 0) False
      , portCase title "neg: total PV11 lengthOfArray (89) rejected on arm 36" params2FailureRoots (mkRouteTx 4 89 [arrEmptyV] noMaterialD 0 0) False
      , portCase title "neg: total PV11 listToArray (90) rejected on arm 36" params2FailureRoots (mkRouteTx 4 90 [listEmptyV] noMaterialD 0 0) False
      , portCase title "neg: total PV11 lookupCoin (95) rejected on arm 36" params2FailureRoots (mkRouteTx 5 95 [semBytesV "", semBytesV "", valEmptyV] noMaterialD 0 0) False
      , portCase title "neg: total PV11 valueData (98) rejected on arm 36" params2FailureRoots (mkRouteTx 6 98 [valEmptyV] noMaterialD 0 0) False
      , portCase title "neg: wrong output slot (92 routed to slot 1) rejected" params2FailureRoots (mkRouteTx 1 92 [listEmptyV, listEmptyV] noMaterialD 12345 18) False
      , portCase title "expiry: rTag == 0 with thread_expiry_v1 withdrawal accepted" params2FailureRoots expiryOkTx True
      , portCase title "expiry neg: rTag == 0 without thread_expiry_v1 withdrawal rejected" params2FailureRoots expiryBaseTx False
      , elseReject ".else rejects minting" (mintingContext mintTx threadPolicyCs)
      , elseReject ".else rejects rewarding" (rewardingContext rewardTx (ScriptCredential inHash))
      ]

semanticExtensionTests :: [TestTree]
semanticExtensionTests =
  let -- > 10,000 B fixtures
      bigStr = BS.replicate 12000 0x61
      bigStrSum = bytesSum 12000 (flatRootModel bigStr)
      bigStrV = semV stringTypeCborM (sumToData bigStrSum) (12000 `div` 4)

      bigBs = BS.replicate 12000 0x2b
      bigBsSum = bytesSum 12000 (flatRootModel bigBs)
      bigBsV = semV bytesTypeCborM (sumToData bigBsSum) (sumMem bigBsSum - 4)

      bigDst256 = BS.replicate 256 0x33
      bigDst10500 = BS.replicate 10500 0x34
      okDst255 = BS.replicate 255 0x35

      -- > 10,000 B integer: 2^81920 (~10,565 B CBOR, 1,281 64-bit words)
      hugeInt = (2 :: Integer) ^ (81920 :: Int)
      hugeIntV = semIntV hugeInt
      hugeIntNode = intNodeD hugeInt
      hugeIntMem = integerMemoryModel hugeInt

      -- Exact G1/G2_scalarMul boundary: 2^4095 (out of bound) vs 2^4095 - 1 (in bound)
      blsBoundBad = (2 :: Integer) ^ (4095 :: Int)
      blsBoundOk = blsBoundBad - 1

      -- Compacted G1 / G2 points (never revealed or uncompressed in failure routes)
      g1PtV = semV "\x9f\x09\xff" (sumToData (bytesSum 48 (h32 0x41))) 18
      g2PtV = semV "\x9f\x0a\xff" (sumToData (bytesSum 96 (h32 0x42))) 36

      -- > 10,000 B 2-element list/array: [bigBs (12,000 B), I 42]
      s42 = intSum 42
      seq1 = prependSeq s42 emptyDataSeq
      seq2 = prependSeq bigBsSum seq1
      arr2Sum = listSum seq2
      arr2Node = listNodeD seq2
      arr2Link = listLinkD bigBsSum seq1
      arrDataType = "\x9f\x0c\x08\xff"
      arr2V = semV arrDataType (sumToData arr2Sum) 2

      -- > 10,000 B List<String> (non-standard element type): [bigStr, "hi"]
      hiSum = bytesSum 2 (flatRootModel "hi")
      strSeq1 = prependSeq hiSum emptyDataSeq
      strSeq2 = prependSeq bigStrSum strSeq1
      strListSum = listSum strSeq2
      strListNode = listNodeD strSeq2
      strListLink = listLinkD bigStrSum strSeq1
      listStrType = "\x9f\x05\x02\xff"
      arrStrType = "\x9f\x0c\x02\xff"
      listStrV = semV listStrType (sumToData strListSum) (3000 + 0)
      arrStrV = semV arrStrType (sumToData strListSum) 2

      -- > 10,000 B ValueConstant (500 entries, MapData payload > 10,000 B)
      (valMapSum, _, _) = mapSumAndNode [(bigBsSum, s42)]
      valType = "\x9f\x0d\xff"
      bigValV = semV valType (sumToData valMapSum) 500
      bigValDataV = semDataV valMapSum

      -- Helper for group-5 progress-3 semantic_item transactions
      mkSemTx tag args res mat =
        let wit = builtinSuccessWitD tag args res mat
            facts = semanticRootsD (h32 0x77) args res
            bIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD wit)) 5 31 3 facts
            bOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD wit)) 5 31 4 facts
         in mkCoreTx [] settleHash bIn bOut (continueRed (verifyArm 0 0 wit))

      -- Helper for group-7 progress-1 semantic_failure_material transactions
      mkFailMatTx tag args mat =
        let wit = builtinFailureWitD tag args mat
            bIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD wit)) 7 36 1 (Constr 0 [])
            bOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD wit)) 7 36 2 (Constr 0 [])
         in mkCoreTx [] settleHash bIn bOut (continueRed (verifyArm 0 0 wit))

      -- Helper for group-7 progress-0 semantic_failure_roots transactions
      semRootOf (Constr 1 [B tc, Constr 0 [B r, I cl, I _], I mem]) = constantHash (chunkRootModel tc) r cl r mem
      semRootOf _ = error "semRootOf"

      mkFailRootsSlotTx slot tag args mat cpuDelta memDelta =
        let (ar, ac) = argsRoot (map semRootOf args)
            pre = machineStateD 3 0 (builtinValH tag 0 ac ar) emptyEnvRootM (h32 0x33) 0 100 100
            post = exactStateModel pre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 cpuDelta memDelta
            wit = builtinFailureWitD tag args mat
            bIn = coreBoundD pre post (blake (serialiseD wit)) 7 36 0 (Constr 0 [])
            bOut = coreBoundD pre post (blake (serialiseD wit)) 7 36 1 (Constr 0 [])
         in mkCoreTx [] (failHashAt slot) bIn bOut (continueRed (verifyArm 0 0 wit))

      mkFailRootsTx = mkFailRootsSlotTx 0

      mkStagedFailTx tag args cpuDelta memDelta =
        let wit = builtinFailureWitD tag args (stagedMaterialD noStaging [])
            post = exactStateModel preMachineStateD 5 errorTermRootM emptyEnvRootM emptyContRootM 7 cpuDelta memDelta
            bIn = coreBoundD preMachineStateD post (blake (serialiseD wit)) 7 36 1 (Constr 0 [])
            bOut = coreBoundD preMachineStateD post (blake (serialiseD wit)) 7 36 2 (Constr 0 [])
         in mkCoreTx [] settleHash bIn bOut (continueRed (verifyArm 0 0 wit))

      -- 12. G1/G2_hashToGroup (60, 67) > 65,536 B msg uncharged staged failure fixtures
      msg65537V = Constr 1 [B bytesTypeCborM, bytesDataSummaryModel 65537 (h32 0x9a), I 8193]
      msg65536V = Constr 1 [B bytesTypeCborM, bytesDataSummaryModel 65536 (h32 0x9b), I 8192]
      dstEmptyV = semBytesV ""
      dst256V = semBytesV bigDst256
      htg256Mat = materialD [bytesNodeD bigDst256] [] [] []

      -- 13. writeBits (80) empty-indices success & O(1) huge-int (mem >= 6) failure fixtures
      seqSumToData sq = Constr 0 [B (seqRoot sq), I (seqLen sq), I (seqCbor sq), I (seqMem sq)]
      wbEmpInp = "\xab\xcd"
      wbEmpArgs = [semanticBytesVal wbEmpInp False, indicesSemanticVal [], boolResultModel True]
      wbEmpRes = semanticBytesVal wbEmpInp False
      wbEmpResRoot = h32 0x56
      wbEmpFacts = semanticRootsD wbEmpResRoot wbEmpArgs wbEmpRes
      wbEmpWit = builtinSuccessWitD 80 wbEmpArgs wbEmpRes (Constr 0 [])
      (wbEmpCpu, wbEmpMem) = case writeBitsBudgetModel 1 0 of
        Constr 0 [I cp, I mm] -> (cp, mm)
        _ -> error "wbEmpBudget"
      wbEmpPost = exactStateModel preMachineStateD 1 wbEmpResRoot emptyEnvRootM (BS.replicate 32 0x22) 0 wbEmpCpu wbEmpMem
      wbEmpHop = writeBitsHopD (Just (writeBitsStartD wbEmpInp 0 emptyDataListRootM)) [] (seqSumToData emptyDataSeq)
      wbEmpIn = coreBoundD preMachineStateD wbEmpPost (blake (serialiseD wbEmpWit)) 5 31 3 wbEmpFacts
      wbEmpOut = coreBoundD preMachineStateD wbEmpPost (blake (serialiseD wbEmpWit)) 5 31 4 wbEmpFacts
      wbEmpTx = mkCoreTx [] settleHash wbEmpIn wbEmpOut (continueRed (writeBitsHopAct 0 0 wbEmpWit 0 wbEmpHop))
      -- Negative: items == [] on non-empty index list [0] (count == 1) must reject
      wbNonEmpTails = suffixesModel [0]
      wbNonEmpRoot = case head wbNonEmpTails of Constr 0 (B r : _) -> r; _ -> error "wbNonEmpRoot"
      wbNonEmpArgs = [semanticBytesVal "\x00" False, indicesSemanticVal [0], boolResultModel True]
      wbNonEmpRes = semanticBytesVal "\x01" False
      wbNonEmpFacts = semanticRootsD wbEmpResRoot wbNonEmpArgs wbNonEmpRes
      wbNonEmpWit = builtinSuccessWitD 80 wbNonEmpArgs wbNonEmpRes (Constr 0 [])
      wbNonEmpHop = writeBitsHopD (Just (writeBitsStartD "\x00" 1 wbNonEmpRoot)) [] (head wbNonEmpTails)
      wbNonEmpIn = coreBoundD preMachineStateD wbEmpPost (blake (serialiseD wbNonEmpWit)) 5 31 3 wbNonEmpFacts
      wbNonEmpLoopOut = coreBoundD preMachineStateD wbEmpPost (blake (serialiseD wbNonEmpWit)) 5 31 3 (loopFactsD wbNonEmpFacts 0 (writeBitsStateD "\x00" wbNonEmpRoot 1))
      wbNonEmpBadTx = mkCoreTx [] inHash wbNonEmpIn wbNonEmpLoopOut (continueRed (writeBitsHopAct 0 0 wbNonEmpWit 0 wbNonEmpHop))
      -- O(1) huge-int bad-index failure (Constr 1 [startOpt, badNode, tailSum])
      wbFailPost0 = exactStateModel preMachineStateD 5 errorTermRootM emptyEnvRootM emptyContRootM 7 0 0
      wbHugeSeq = prependSeq (intSum hugeInt) emptyDataSeq
      wbHugeIdxV = semV indicesTypeCborM (sumToData (listSum wbHugeSeq)) 1
      wbHugeArgs = [semanticBytesVal "\x00" False, wbHugeIdxV, boolResultModel True]
      wbHugeWit = builtinFailureWitD 80 wbHugeArgs (Constr 0 [])
      wbHugeHop0 = Constr 1 [Constr 0 [writeBitsStartD "\x00" 1 (seqRoot wbHugeSeq)], hugeIntNode, seqSumToData emptyDataSeq]
      wbHugeIn = coreBoundD preMachineStateD wbFailPost0 (blake (serialiseD wbHugeWit)) 7 36 1 (Constr 0 [])
      wbHugeOut = coreBoundD preMachineStateD wbFailPost0 (blake (serialiseD wbHugeWit)) 7 36 2 (Constr 0 [])
      wbHugeTx0 = mkCoreTx [] settleHash wbHugeIn wbHugeOut (continueRed (writeBitsHopAct 0 0 wbHugeWit 1 wbHugeHop0))
      -- Multi-hop continuation: [0, hugeInt] -> hop 0 skips 0, hop 1 proves hugeInt via Constr 1
      wbContSeq = prependSeq (intSum 0) wbHugeSeq
      wbContIdxV = semV indicesTypeCborM (sumToData (listSum wbContSeq)) 2
      wbContArgs = [semanticBytesVal "\x00" False, wbContIdxV, boolResultModel True]
      wbContWit = builtinFailureWitD 80 wbContArgs (Constr 0 [])
      wbContHop0 = writeBitsHopD (Just (writeBitsStartD "\x00" 2 (seqRoot wbContSeq))) [0] (seqSumToData wbHugeSeq)
      wbContHop1 = Constr 1 [Constr 1 [], hugeIntNode, seqSumToData emptyDataSeq]
      wbContIn0 = coreBoundD preMachineStateD wbFailPost0 (blake (serialiseD wbContWit)) 7 36 1 (Constr 0 [])
      wbContMid = coreBoundD preMachineStateD wbFailPost0 (blake (serialiseD wbContWit)) 7 36 1 (loopFactsD (Constr 0 []) 1 (writeBitsWalkD 1 (seqRoot wbHugeSeq)))
      wbContEnd = coreBoundD preMachineStateD wbFailPost0 (blake (serialiseD wbContWit)) 7 36 2 (Constr 0 [])
      wbContTx0 = mkCoreTx [] inHash wbContIn0 wbContMid (continueRed (writeBitsHopAct 0 0 wbContWit 1 wbContHop0))
      wbContTx1 = mkCoreTx [] settleHash wbContMid wbContEnd (continueRed (writeBitsHopAct 0 0 wbContWit 2 wbContHop1))
      -- Exact boundary mem == 6 (2^64) accepted vs mem == 5 (2^64 - 1) rejected on Constr 1
      wbMem6Seq = prependSeq (intSum constrIdx2p64) emptyDataSeq
      wbMem6Wit = builtinFailureWitD 80 [semanticBytesVal "\x00" False, semV indicesTypeCborM (sumToData (listSum wbMem6Seq)) 1, boolResultModel True] (Constr 0 [])
      wbMem6Hop = Constr 1 [Constr 0 [writeBitsStartD "\x00" 1 (seqRoot wbMem6Seq)], intNodeD constrIdx2p64, seqSumToData emptyDataSeq]
      wbMem6Tx = mkCoreTx [] settleHash (coreBoundD preMachineStateD wbFailPost0 (blake (serialiseD wbMem6Wit)) 7 36 1 (Constr 0 [])) (coreBoundD preMachineStateD wbFailPost0 (blake (serialiseD wbMem6Wit)) 7 36 2 (Constr 0 [])) (continueRed (writeBitsHopAct 0 0 wbMem6Wit 1 wbMem6Hop))
      wbMem5Seq = prependSeq (intSum constrIdxMaxOk) emptyDataSeq
      wbMem5Wit = builtinFailureWitD 80 [semanticBytesVal "\x00" False, semV indicesTypeCborM (sumToData (listSum wbMem5Seq)) 1, boolResultModel True] (Constr 0 [])
      wbMem5Hop = Constr 1 [Constr 0 [writeBitsStartD "\x00" 1 (seqRoot wbMem5Seq)], intNodeD constrIdxMaxOk, seqSumToData emptyDataSeq]
      wbMem5Tx = mkCoreTx [] settleHash (coreBoundD preMachineStateD wbFailPost0 (blake (serialiseD wbMem5Wit)) 7 36 1 (Constr 0 [])) (coreBoundD preMachineStateD wbFailPost0 (blake (serialiseD wbMem5Wit)) 7 36 2 (Constr 0 [])) (continueRed (writeBitsHopAct 0 0 wbMem5Wit 1 wbMem5Hop))

      opaqueVal = Constr 2 [B (h32 0x99)]
      expCost = 607153 + 231697 * hugeIntMem * 1 + 53144 * hugeIntMem * 1 * 1
      expCpu = expCost + expCost `div` 2

      -- 8. constrData (37) out-of-range index failure fixtures
      constrIdx2p64 = (2 :: Integer) ^ (64 :: Int)
      constrIdxMaxOk = constrIdx2p64 - 1
      emptyDataListV = semV (tyCbor (TList TData)) (sumToData (listSum emptyDataSeq)) 0

      -- 9. G1/G2_uncompress (59, 66) > 9,215 B wrong-length failure fixtures
      bs48 = BS.replicate 48 0xc0
      bs96 = BS.replicate 96 0xc0

      -- 10. G1/G2_hashToGroup (60, 67) 10,000 B staged msg success fixtures
      msg10k = patternBytes 10000 7
      dstShort = "BLS_SIG_BLS12381G2_XMD:SHA-256_SSWU_RO_POP_"
      stHtg = stageOperands [msg10k]
      g1HtgOut = Builtins.fromBuiltin (Builtins.bls12_381_G1_compress (Builtins.bls12_381_G1_hashToGroup (Builtins.toBuiltin msg10k) (Builtins.toBuiltin dstShort)))
      g2HtgOut = Builtins.fromBuiltin (Builtins.bls12_381_G2_compress (Builtins.bls12_381_G2_hashToGroup (Builtins.toBuiltin msg10k) (Builtins.toBuiltin dstShort)))
      g1HtgRes = semV "\x9f\x09\xff" (sumToData (bytesSum 48 (flatRootModel g1HtgOut))) 18
      g2HtgRes = semV "\x9f\x0a\xff" (sumToData (bytesSum 96 (flatRootModel g2HtgOut))) 36
      g1HtgBadRes = semV "\x9f\x09\xff" (sumToData (bytesSum 48 (flatRootModel (flipLastByte g1HtgOut)))) 18
      htgArgs = [semanticBytesVal msg10k False, semanticBytesVal dstShort False]
      htgMat = stagedMaterialD stHtg [stagedOp 0, inlineOp dstShort]
      htgBadDstArgs = [semanticBytesVal msg10k False, semanticBytesVal bigDst256 False]
      htgBadDstMat = stagedMaterialD stHtg [stagedOp 0, inlineOp bigDst256]

      mkStagedTx tag args res mat refIns =
        let wit = builtinSuccessWitD tag args res mat
            facts = semanticRootsD BS.empty args res
            bIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD wit)) 5 31 3 facts
            bOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD wit)) 5 31 4 facts
         in mkCoreTx refIns settleHash bIn bOut (continueRed (verifyArm 0 0 wit))

      -- 11. O(1) chooseList (31), mkCons (32), nullList (35) on > 9,215 B non-flat lists
      emptyListNode = listNodeD emptyDataSeq
      emptyListStrV = semV listStrType (sumToData (listSum emptyDataSeq)) 0
      emptyListStrBadMemV = semV listStrType (sumToData (listSum emptyDataSeq)) 1
      g1ElemSum = bytesSum 48 (h32 0x41)
      g1Seq199 = iterate (prependSeq g1ElemSum) emptyDataSeq !! 199
      g1Seq200 = prependSeq g1ElemSum g1Seq199
      g1Seq201 = prependSeq g1ElemSum g1Seq200
      g1List200Sum = listSum g1Seq200
      g1List200Node = listNodeD g1Seq200
      g1List200Link = listLinkD g1ElemSum g1Seq199
      listG1Type = "\x9f\x05\x09\xff"
      listG1V = semV listG1Type (sumToData g1List200Sum) (200 * 18)
      listG1ResV = semV listG1Type (sumToData (listSum g1Seq201)) (201 * 18)
      listG1BadMemV = semV listG1Type (sumToData (listSum g1Seq201)) (201 * 18 + 1)
      strSeq3 = prependSeq bigStrSum strSeq2
      listStrConsRes = semV listStrType (sumToData (listSum strSeq3)) 6000
      valSeq1 = prependSeq valMapSum emptyDataSeq
      valSeq2 = prependSeq valMapSum valSeq1
      valListSum = listSum valSeq1
      valListNode = listNodeD valSeq1
      valListLink = listLinkD valMapSum emptyDataSeq
      listValType = "\x9f\x05\x0d\xff"
      listValV = semV listValType (sumToData valListSum) 500
      listValResV = semV listValType (sumToData (listSum valSeq2)) 1000
   in [ -- 1. trace (tag 28) on > 10,000 B StringConstant
        portCase
          "fraud_proofs/validation_trace/cek_core_semantic_choose.main"
          "trace (tag 28) accepts >10KB StringConstant with OpaqueValue result"
          params2
          (mkSemTx 28 [bigStrV, opaqueVal] opaqueVal noMaterialD)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_choose.main"
          "trace (tag 28) rejects mismatched result"
          params2
          (mkSemTx 28 [bigStrV, opaqueVal] (semIntV 1) noMaterialD)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_choose.main"
          "trace (tag 28) rejects ByteString arg0 instead of String"
          params2
          (mkSemTx 28 [bigBsV, opaqueVal] opaqueVal noMaterialD)
          False
      , -- 2. lengthOfArray (tag 89) & listToArray (tag 90) on > 10,000 B collections
        portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_select.main"
          "lengthOfArray (tag 89) accepts >10KB Array<Data>"
          params2
          (mkSemTx 89 [arr2V] (semIntV 2) (materialD [arr2Node] [arr2Link] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_select.main"
          "lengthOfArray (tag 89) rejects wrong count (3 instead of 2)"
          params2
          (mkSemTx 89 [arr2V] (semIntV 3) (materialD [arr2Node] [arr2Link] [] []))
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_select.main"
          "lengthOfArray (tag 89) rejects ListConstant instead of ArrayConstant"
          params2
          (mkSemTx 89 [listStrV] (semIntV 2) (materialD [strListNode] [strListLink] [] []))
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_select.main"
          "listToArray (tag 90) accepts >10KB List<String> -> Array<String>"
          params2
          (mkSemTx 90 [listStrV] arrStrV (materialD [strListNode] [strListLink] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_select.main"
          "listToArray (tag 90) rejects wrong result memory (3 instead of 2)"
          params2
          (mkSemTx 90 [listStrV] (semV arrStrType (sumToData strListSum) 3) (materialD [strListNode] [strListLink] [] []))
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_select.main"
          "listToArray (tag 90) rejects unflipped List type on result"
          params2
          (mkSemTx 90 [listStrV] (semV listStrType (sumToData strListSum) 2) (materialD [strListNode] [strListLink] [] []))
          False
      , -- 3. valueData (tag 98) on > 10,000 B ValueConstant
        portCase
          "fraud_proofs/validation_trace/cek_core_semantic_data_scalar.main"
          "valueData (tag 98) accepts >10KB ValueConstant -> DataConstant"
          params2
          (mkSemTx 98 [bigValV] bigValDataV noMaterialD)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_data_scalar.main"
          "valueData (tag 98) rejects wrong result memory (entry count instead of Data memory)"
          params2
          (mkSemTx 98 [bigValV] (semV dataTypeCborM (sumToData valMapSum) 500) noMaterialD)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_data_scalar.main"
          "valueData (tag 98) rejects DataConstant source instead of ValueConstant"
          params2
          (mkSemTx 98 [bigValDataV] bigValDataV noMaterialD)
          False
      , -- 4. Semantic failure material: G1/G2_hashToGroup (60, 67)
        portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G1_hashToGroup (60) accepts >10KB msg + 256B dst failure without revealing msg"
          params2
          (mkFailMatTx 60 [bigBsV, semBytesV bigDst256] (materialD [bytesNodeD bigDst256] [] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G2_hashToGroup (67) accepts >10KB msg + >10KB dst failure"
          params2
          (mkFailMatTx 67 [bigBsV, semBytesV bigDst10500] (materialD [bytesNodeD bigDst10500] [] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G1_hashToGroup (60) rejects valid 255B dst"
          params2
          (mkFailMatTx 60 [bigBsV, semBytesV okDst255] (materialD [bytesNodeD okDst255] [] [] []))
          False
      , -- 5. Semantic failure material: G1/G2_scalarMul (56, 63)
        portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G1_scalarMul (56) accepts >10KB scalar (empty spD) without revealing point"
          params2
          (mkFailMatTx 56 [hugeIntV, g1PtV] (materialD [hugeIntNode] [] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G2_scalarMul (63) accepts exact boundary 2^4095 via spD"
          params2
          (mkFailMatTx 63 [semIntV blsBoundBad, g2PtV] (materialD [intNodeD blsBoundBad] [] [] [B (serialiseD (I blsBoundBad))]))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G1_scalarMul (56) rejects in-bound 2^4095 - 1 via spD"
          params2
          (mkFailMatTx 56 [semIntV blsBoundOk, g1PtV] (materialD [intNodeD blsBoundOk] [] [] [B (serialiseD (I blsBoundOk))]))
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G1_scalarMul (56) rejects in-bound 2^4095 - 1 with empty spD"
          params2
          (mkFailMatTx 56 [semIntV blsBoundOk, g1PtV] (materialD [intNodeD blsBoundOk] [] [] []))
          False
      , -- 6. Semantic failure material: expModInteger (87)
        portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "expModInteger (87) accepts >10KB base & exp with mod = 0"
          params2
          (mkFailMatTx 87 [hugeIntV, hugeIntV, semIntV 0] (materialD [intNodeD 0] [] [] [B (serialiseD (I 0))]))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "expModInteger (87) accepts >10KB base & exp with mod = -1"
          params2
          (mkFailMatTx 87 [hugeIntV, hugeIntV, semIntV (-1)] (materialD [intNodeD (-1)] [] [] [B (serialiseD (I (-1)))]))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "expModInteger (87) accepts >10KB modulus (empty spD)"
          params2
          (mkFailMatTx 87 [hugeIntV, hugeIntV, hugeIntV] (materialD [hugeIntNode] [] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "expModInteger (87) accepts mod = 5 with >10KB base (2 nodes)"
          params2
          (mkFailMatTx 87 [hugeIntV, semIntV 3, semIntV 5] (materialD [intNodeD 5, hugeIntNode] [] [] [B (serialiseD (I 5))]))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "expModInteger (87) accepts mod = 5 with >10KB exponent (2 nodes)"
          params2
          (mkFailMatTx 87 [semIntV 3, hugeIntV, semIntV 5] (materialD [intNodeD 5, hugeIntNode] [] [] [B (serialiseD (I 5))]))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "expModInteger (87) rejects non-failing mod = 1 even with >10KB base"
          params2
          (mkFailMatTx 87 [hugeIntV, semIntV 3, semIntV 1] (materialD [intNodeD 1, hugeIntNode] [] [] [B (serialiseD (I 1))]))
          False
      , -- 7. Semantic failure roots: charged failure budgets for tags 56, 60, 87
        portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G1_hashToGroup (60) charged failure budget accepted and routed to slot 0 (material)"
          params2FailureRoots
          (mkFailRootsTx 60 [bigBsV, semBytesV bigDst256] (materialD [bytesNodeD bigDst256] [] [] []) (52538055 + 1500 * 3756) 18)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G1_hashToGroup (60) with uncharged (0, 0) budget rejected"
          params2FailureRoots
          (mkFailRootsTx 60 [bigBsV, semBytesV bigDst256] (materialD [bytesNodeD bigDst256] [] [] []) 0 0)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G1_scalarMul (56) charged failure budget accepted and routed to slot 0 (material)"
          params2FailureRoots
          (mkFailRootsTx 56 [hugeIntV, g1PtV] (materialD [hugeIntNode] [] [] []) (76433006 + hugeIntMem * 8868) 18)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "expModInteger (87) Constr 0 mat charged failure budget accepted and routed to slot 0 (material)"
          params2FailureRoots
          (mkFailRootsTx 87 [hugeIntV, hugeIntV, semIntV 0] (materialD [intNodeD 0] [] [] [B (serialiseD (I 0))]) expCpu 1)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "expModInteger (87) off-by-one failure CPU budget rejected"
          params2FailureRoots
          (mkFailRootsTx 87 [hugeIntV, hugeIntV, semIntV 0] (materialD [intNodeD 0] [] [] [B (serialiseD (I 0))]) (expCpu - 1) 1)
          False
      , -- 8. constrData (37) out-of-range index failure (failure_roots + failure_material)
        portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "constrData (37) idx = -1 routes to slot 0 (failure_material) with (0, 0)"
          params2FailureRoots
          (mkFailRootsTx 37 [semIntV (-1), emptyDataListV] (materialD [intNodeD (-1)] [] [] [B (serialiseD (I (-1)))]) 0 0)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "constrData (37) with non-zero CPU budget rejected"
          params2FailureRoots
          (mkFailRootsTx 37 [semIntV (-1), emptyDataListV] (materialD [intNodeD (-1)] [] [] [B (serialiseD (I (-1)))]) 1 0)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "constrData (37) accepts idx = -1 via spD"
          params2
          (mkFailMatTx 37 [semIntV (-1), emptyDataListV] (materialD [intNodeD (-1)] [] [] [B (serialiseD (I (-1)))]))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "constrData (37) accepts exact boundary idx = 2^64 O(1) with empty spD"
          params2
          (mkFailMatTx 37 [semIntV constrIdx2p64, emptyDataListV] (materialD [intNodeD constrIdx2p64] [] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "constrData (37) accepts >10KB idx = 2^81920 O(1) with empty spD"
          params2
          (mkFailMatTx 37 [hugeIntV, emptyDataListV] (materialD [hugeIntNode] [] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "constrData (37) rejects valid idx = 0"
          params2
          (mkFailMatTx 37 [semIntV 0, emptyDataListV] (materialD [intNodeD 0] [] [] [B (serialiseD (I 0))]))
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "constrData (37) rejects max valid idx = 2^64 - 1 via spD"
          params2
          (mkFailMatTx 37 [semIntV constrIdxMaxOk, emptyDataListV] (materialD [intNodeD constrIdxMaxOk] [] [] [B (serialiseD (I constrIdxMaxOk))]))
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "constrData (37) rejects max valid idx = 2^64 - 1 with empty spD"
          params2
          (mkFailMatTx 37 [semIntV constrIdxMaxOk, emptyDataListV] (materialD [intNodeD constrIdxMaxOk] [] [] []))
          False
      , -- 9. G1/G2_uncompress (59, 66) > 9,215 B wrong-length failure
        portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G1_uncompress (59) >9KB input routes to slot 0 (failure_material) with (0, 0)"
          params2FailureRoots
          (mkFailRootsTx 59 [bigBsV] (materialD [bytesNodeD bigBs] [] [] []) 0 0)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G2_uncompress (66) >9KB input routes to slot 0 (failure_material) with (0, 0)"
          params2FailureRoots
          (mkFailRootsTx 66 [bigBsV] (materialD [bytesNodeD bigBs] [] [] []) 0 0)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G1_uncompress (59) with non-zero CPU budget rejected"
          params2FailureRoots
          (mkFailRootsTx 59 [bigBsV] (materialD [bytesNodeD bigBs] [] [] []) 1 0)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G1_uncompress (59) accepts >9KB (12,000 B /= 48) without revealing bytes"
          params2
          (mkFailMatTx 59 [bigBsV] (materialD [bytesNodeD bigBs] [] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G2_uncompress (66) accepts >9KB (12,000 B /= 96) without revealing bytes"
          params2
          (mkFailMatTx 66 [bigBsV] (materialD [bytesNodeD bigBs] [] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G1_uncompress (59) rejects 48 B input (must use charged failure_bls_uncompress)"
          params2
          (mkFailMatTx 59 [semBytesV bs48] (materialD [bytesNodeD bs48] [] [] []))
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G2_uncompress (66) rejects 96 B input (must use charged failure_bls_uncompress)"
          params2
          (mkFailMatTx 66 [semBytesV bs96] (materialD [bytesNodeD bs96] [] [] []))
          False
      , -- 10. G1/G2_hashToGroup (60, 67) > 9,215 B msg success in cek_core_staged_bytes
        portCase
          "fraud_proofs/validation_trace/cek_core_staged_bytes.main"
          "G1_hashToGroup (60) accepts 10,000 B staged msg + 43 B dst under L1 cap"
          params2
          (mkStagedTx 60 htgArgs g1HtgRes htgMat (stRefInputs stHtg))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_bytes.main"
          "G2_hashToGroup (67) accepts 10,000 B staged msg + 43 B dst under L1 cap"
          params2
          (mkStagedTx 67 htgArgs g2HtgRes htgMat (stRefInputs stHtg))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_bytes.main"
          "G1_hashToGroup (60) rejects tampered G1 output point"
          params2
          (mkStagedTx 60 htgArgs g1HtgBadRes htgMat (stRefInputs stHtg))
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_bytes.main"
          "G1_hashToGroup (60) rejects 256 B dst (> 255)"
          params2
          (mkStagedTx 60 htgBadDstArgs g1HtgRes htgBadDstMat (stRefInputs stHtg))
          False
      , -- 11. O(1) chooseList (31), nullList (35), mkCons (32) on > 9,215 B non-flat lists
        portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_construct.main"
          "chooseList (31) accepts >9.8KB non-empty List<BlsG1> O(1)"
          params2
          (mkSemTx 31 [listG1V, opaqueVal, semIntV 7] (semIntV 7) (materialD [g1List200Node] [g1List200Link] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_construct.main"
          "chooseList (31) accepts empty List<String> O(1)"
          params2
          (mkSemTx 31 [emptyListStrV, opaqueVal, semIntV 7] opaqueVal (materialD [emptyListNode] [] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_construct.main"
          "nullList (35) accepts >12KB non-empty List<String> -> False O(1)"
          params2
          (mkSemTx 35 [listStrV] (boolResultModel False) (materialD [strListNode] [strListLink] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_construct.main"
          "nullList (35) accepts empty List<String> -> True O(1)"
          params2
          (mkSemTx 35 [emptyListStrV] (boolResultModel True) (materialD [emptyListNode] [] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_construct.main"
          "mkCons (32) O(1) prepends BlsG1 onto >9.8KB List<BlsG1> (200 -> 201)"
          params2
          (mkSemTx 32 [g1PtV, listG1V] listG1ResV (materialD [g1List200Node] [g1List200Link] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_construct.main"
          "mkCons (32) O(1) prepends >12KB String onto >12KB List<String>"
          params2
          (mkSemTx 32 [bigStrV, listStrV] listStrConsRes (materialD [strListNode] [strListLink] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_construct.main"
          "mkCons (32) O(1) prepends >10KB Value onto >10KB List<Value>"
          params2
          (mkSemTx 32 [bigValV, listValV] listValResV (materialD [valListNode] [valListLink] [] []))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_construct.main"
          "mkCons (32) rejects off-by-one result memory on List<BlsG1>"
          params2
          (mkSemTx 32 [g1PtV, listG1V] listG1BadMemV (materialD [g1List200Node] [g1List200Link] [] []))
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_construct.main"
          "mkCons (32) rejects mismatched element type (ByteString onto List<String>)"
          params2
          (mkSemTx 32 [bigBsV, listStrV] listStrConsRes (materialD [strListNode] [strListLink] [] []))
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_list_construct.main"
          "nullList (35) rejects empty List<String> with non-zero srcMem = 1"
          params2
          (mkSemTx 35 [emptyListStrBadMemV] (boolResultModel True) (materialD [emptyListNode] [] [] []))
          False
      , -- 12. G1/G2_hashToGroup (60, 67) > 65,536 B msg uncharged staged failure (slot 1)
        portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G1_hashToGroup (60) msg=65537B dst=\"\" routes to slot 1 (staged_failure) uncharged"
          params2FailureRoots
          (mkFailRootsSlotTx 1 60 [msg65537V, dstEmptyV] (stagedMaterialD noStaging []) 0 0)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G2_hashToGroup (67) msg=65537B dst=\"\" routes to slot 1 (staged_failure) uncharged"
          params2FailureRoots
          (mkFailRootsSlotTx 1 67 [msg65537V, dstEmptyV] (stagedMaterialD noStaging []) 0 0)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G1_hashToGroup (60) msg=65537B dst=\"\" routed to slot 0 rejected"
          params2FailureRoots
          (mkFailRootsSlotTx 0 60 [msg65537V, dstEmptyV] noMaterialD 0 0)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_failure.main"
          "G1_hashToGroup (60) msg=65537B dst=\"\" accepted uncharged (0, 0)"
          params2
          (mkStagedFailTx 60 [msg65537V, dstEmptyV] 0 0)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_failure.main"
          "G2_hashToGroup (67) msg=65537B dst=\"\" accepted uncharged (0, 0)"
          params2
          (mkStagedFailTx 67 [msg65537V, dstEmptyV] 0 0)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_failure.main"
          "G1_hashToGroup (60) msg=65536B dst=\"\" (in-bound) rejected by staged_failure"
          params2
          (mkStagedFailTx 60 [msg65536V, dstEmptyV] 0 0)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G1_hashToGroup (60) msg=65537B dst=256B routes to slot 1 (staged_failure) uncharged"
          params2FailureRoots
          (mkFailRootsSlotTx 1 60 [msg65537V, dst256V] (stagedMaterialD noStaging []) 0 0)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G2_hashToGroup (67) msg=65537B dst=256B routes to slot 1 (staged_failure) uncharged"
          params2FailureRoots
          (mkFailRootsSlotTx 1 67 [msg65537V, dst256V] (stagedMaterialD noStaging []) 0 0)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main"
          "G1_hashToGroup (60) msg=65537B dst=256B routed to slot 0 rejected"
          params2FailureRoots
          (mkFailRootsSlotTx 0 60 [msg65537V, dst256V] htg256Mat (52538055 + 8193 * 3756) 18)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_failure.main"
          "G1_hashToGroup (60) msg=65537B dst=256B accepted uncharged (0, 0)"
          params2
          (mkStagedFailTx 60 [msg65537V, dst256V] 0 0)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_failure.main"
          "G2_hashToGroup (67) msg=65537B dst=256B accepted uncharged (0, 0)"
          params2
          (mkStagedFailTx 67 [msg65537V, dst256V] 0 0)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_failure.main"
          "G1_hashToGroup (60) msg=65537B dst=256B non-zero CPU rejected by staged_failure"
          params2
          (mkStagedFailTx 60 [msg65537V, dst256V] 1 0)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G1_hashToGroup (60) msg=65537B dst=256B rejected by slot 0 (failure_material)"
          params2
          (mkFailMatTx 60 [msg65537V, dst256V] htg256Mat)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G2_hashToGroup (67) msg=65537B dst=256B rejected by slot 0 (failure_material)"
          params2
          (mkFailMatTx 67 [msg65537V, dst256V] htg256Mat)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main"
          "G1_hashToGroup (60) msg=65536B dst=256B still accepted by slot 0 (failure_material)"
          params2
          (mkFailMatTx 60 [msg65536V, dst256V] htg256Mat)
          True
      , -- 13. writeBits (80) empty-indices success & O(1) huge-int (mem >= 6) failure
        portCase
          "fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main"
          "writeBits (80) empty indices == [] completes on hop 0"
          params2
          wbEmpTx
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main"
          "writeBits (80) empty hop items == [] rejected when count > 0"
          params2
          wbNonEmpBadTx
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main"
          "writeBits (80) O(1) Constr 1 huge-int (2^81920) failure accepted on hop 0"
          params2
          wbHugeTx0
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main"
          "writeBits (80) multi-hop [0, 2^81920] hop 0 skips valid index 0"
          params2
          wbContTx0
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main"
          "writeBits (80) multi-hop [0, 2^81920] hop 1 halts on O(1) Constr 1 huge-int"
          params2
          wbContTx1
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main"
          "writeBits (80) O(1) Constr 1 exact boundary mem == 6 (2^64) accepted"
          params2
          wbMem6Tx
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main"
          "writeBits (80) O(1) Constr 1 mem == 5 (2^64 - 1) rejected"
          params2
          wbMem5Tx
          False
      ]
