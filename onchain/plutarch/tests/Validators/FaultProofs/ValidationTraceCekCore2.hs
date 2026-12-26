{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential tests for Batch 2 of the @validation_trace/cek_core_*@
validators (@P151 + P152@ — all 17 remaining @cek_core_*@ validators, 34
@.spend@/@.else@ handlers):

* P151 (8): @cek_core_{type_failure_kinds,bls_final,direct_scalar,direct_structured,failure_known,map_start_budget,failure_bls_uncompress,map_start_nodes}.main@
* P152 (9): @cek_core_{bls_roots,map_start_roots,type_failure_roots,failure_budget,pv11_semantics,bls_budget,pv11_budget,builtin_roots,builtin_budget}.main@
-}
module Validators.FaultProofs.ValidationTraceCekCore2 (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusLedgerApi.V3 (Data (..), ScriptHash (..), toBuiltin, toData)
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, evaluated, preprodScripts, units)
import Testing.Tx (Tx (..), spendingContext)
import Validators.FaultProofs.ValidationTraceCekCore1Model

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "P151+P152 validation_trace CEK core validators (17 validators)"
    [ testGroup "BLS, MapStart & TypeFailure (8)" (blsMapTypeTests ledger)
    , testGroup "Direct, Failure, PV11 & Builtin Roots/Budget (9)" (builtinTests ledger)
    , testGroup "Phase 4 extensions: 6a (20-leaf BLS) & 6b-Part1 (builtin_budget)" phase4ExtensionTests
    ]

params2 :: [Data]
params2 = [B settleHashBS, B threadPolicyBS]

-- BLS expression & value helpers -----------------------------------------------

blsExprHash :: Integer -> ByteString -> ByteString -> ByteString
blsExprHash tag l r =
  blake ("MidgardCekBlsExpressionV1\x83" <> cborUint tag <> cborItem l <> cborItem r)

blsMlValH :: ByteString -> ByteString
blsMlValH e = valueHash ("\x82\x05" <> cborItem e)

-- BLS12-381 G1/G2 generator constants (matching CekMachine2.hs:409-413)
g1GenBS, g2GenBS :: ByteString
g1GenBS = hexBS "97f1d3a73197d7942695638c4fa9ac0fc3688c4f9774b905a14e3a3f171bac586c55e83ff97a1aeffb3af00adb22c6bb"
g2GenBS = hexBS "93e02b6052719f607dacd3a088274f65596bd0d09920b61ab5da61bbdc7f5049334cf11213945d57e5ac7d055d042b7e024aa2b2f08f0a91260805272dc51051c6e47ad4fa403b02b4510b647ae3d1770bac0326a805bbefd48056c8c121bdb8"

g1GenWit, g2GenWit :: Data
g1GenWit = Constr 0 [B (hexBS "9f09ff"), B (hexBS "583097f1d3a73197d7942695638c4fa9ac0fc3688c4f9774b905a14e3a3f171bac586c55e83ff97a1aeffb3af00adb22c6bb")]
g2GenWit = Constr 0 [B (hexBS "9f0aff"), B (hexBS "5f584093e02b6052719f607dacd3a088274f65596bd0d09920b61ab5da61bbdc7f5049334cf11213945d57e5ac7d055d042b7e024aa2b2f08f0a91260805272dc510515820c6e47ad4fa403b02b4510b647ae3d1770bac0326a805bbefd48056c8c121bdb8ff")]

g1GenRoot, g2GenRoot :: ByteString
g1GenRoot =
  let s = bytesSum 48 (flatRootModel g1GenBS)
   in constantHash (chunkRootModel (hexBS "9f09ff")) (sumRoot s) (sumCbor s) (sumRoot s) 18
g2GenRoot =
  let s = bytesSum 96 (flatRootModel g2GenBS)
   in constantHash (chunkRootModel (hexBS "9f0aff")) (sumRoot s) (sumCbor s) (sumRoot s) 36

-- TypeScript golden emptyMapStepHex from cek-machine-v1.test.ak:1632 (tag 38 mapData [])
decodeCoreEvidence :: ByteString -> (Data, Data, Data)
decodeCoreEvidence bs = case deserialiseD bs of
  Constr 0 [pre, post, wit] -> (pre, post, wit)
  other -> error ("decodeCoreEvidence: " <> show other)

emptyMapStepHex :: ByteString
emptyMapStepHex =
  hexBS "d8799fd8799f030058203dbaddfafb4c4475e45ba4c3f53a37be05bf4f4f4c06aa1f4f2ed6928f03467d58200b986961db44e461e897c3b03109b7f23a5270e9de71c608e518a153d57a24a7582053163c160dcec15695dabe0bccf6afc7f0e12db206392865db2feb0497ac838b001a0002542f190340ffd8799f080058206fffa27ed4081de72e24c0168dcc4da3b9c33c07e33bb8aefd704b16d8d939c958200b986961db44e461e897c3b03109b7f23a5270e9de71c608e518a153d57a24a7582053163c160dcec15695dabe0bccf6afc7f0e12db206392865db2feb0497ac838b001a0002542f190340ffd905199f18269fd8799fd8799f469f05060808ff4180ffffffd8799fd8799f439f08ff41a0ffffd8799fd87c9f0058208c446a903f125939fd6e036b313c52340c9ac0539e6730f08e95eaec9052fa560104ffd87a80d87a80d87b9f005820bbcb3bff6f87a2005a336b6cb5fe5fbea093815716945279140f31aec8cbaba20104ffd87a80d87a80ffffff"

-- BLS, MapStart & TypeFailure (8 validators) -----------------------------------

blsMapTypeTests :: Ledger -> [TestTree]
blsMapTypeTests ledger =
  let h01 = h32 1
      h02 = h32 2

      -- 1-3. BLS finalVerify pipeline (group 8, arm 37)
      mlExpr = Constr 0 [g1GenWit, g2GenWit]
      mlExprR = blsExprHash 0 g1GenRoot g2GenRoot
      (blsArgsR, blsArgsC) = argsRoot [blsMlValH mlExprR, blsMlValH mlExprR]
      blsPre = machineStateD 3 0 (builtinValH 70 0 blsArgsC blsArgsR) emptyEnvRootM emptyContRootM 0 100 100
      blsPost = machineStateD 1 0 (inlineConstRoot TBool (boolD True)) emptyEnvRootM emptyContRootM 0 (100 + 333849714) 101
      blsWit = Constr 37 [B mlExprR, B mlExprR, mlExpr, mlExpr, boolV True]
      blsWitH = blake (serialiseD blsWit)
      -- bls_budget (progress 0 -> 1)
      blsBudIn = coreBoundD blsPre blsPost blsWitH 8 37 0 (Constr 0 [])
      blsBudOut = coreBoundD blsPre blsPost blsWitH 8 37 1 (Constr 0 [])
      blsBudBadPost = machineStateD 1 0 (inlineConstRoot TBool (boolD True)) emptyEnvRootM emptyContRootM 0 (100 + 333849713) 101
      blsBudBadIn = coreBoundD blsPre blsBudBadPost blsWitH 8 37 0 (Constr 0 [])
      blsBudBadOut = coreBoundD blsPre blsBudBadPost blsWitH 8 37 1 (Constr 0 [])
      -- bls_roots (progress 1 -> 2)
      blsRootsIn = coreBoundD blsPre blsPost blsWitH 8 37 1 (Constr 0 [])
      blsRootsOut = coreBoundD blsPre blsPost blsWitH 8 37 2 (Constr 0 [])
      blsRootsBadWit = Constr 37 [B h01, B mlExprR, mlExpr, mlExpr, boolV True]
      blsRootsBadIn = coreBoundD blsPre blsPost (blake (serialiseD blsRootsBadWit)) 8 37 1 (Constr 0 [])
      blsRootsBadOut = coreBoundD blsPre blsPost (blake (serialiseD blsRootsBadWit)) 8 37 2 (Constr 0 [])
      -- bls_final (progress 2 -> 3)
      blsFinIn = coreBoundD blsPre blsPost blsWitH 8 37 2 (Constr 0 [])
      blsFinOut = coreBoundD blsPre blsPost blsWitH 8 37 3 (Constr 0 [])
      blsFinBadWit = Constr 37 [B mlExprR, B mlExprR, mlExpr, mlExpr, boolV False]
      blsFinBadIn = coreBoundD blsPre blsPost (blake (serialiseD blsFinBadWit)) 8 37 2 (Constr 0 [])
      blsFinBadOut = coreBoundD blsPre blsPost (blake (serialiseD blsFinBadWit)) 8 37 3 (Constr 0 [])

      -- 4-6. Map-conversion start pipeline (group 6, arm 32: tag 38 mapData [])
      (mapPre, mapPost, mapWit) = decodeCoreEvidence emptyMapStepHex
      mapWitH = blake (serialiseD mapWit)
      -- Compacted arguments & result for mapData [] (from emptyMapStepHex):
      -- List<Pair<Data, Data>> empty: type = 9f 05 06 08 08 ff, payload = ListData empty (root = listSum emptyDataSeq, cborLen=1, mem=4), mem = 0
      -- MapData empty: type = 9f 08 ff, payload = MapData empty (cborLen=1, mem=4), mem = 4
      emptyListPairArg = semV (tyCbor (TList (TPair TData TData))) (sumToData (listSum emptyDataSeq)) 0
      (emptyMapS, _, _) = mapSumAndNode []
      emptyMapRes = semDataV emptyMapS
      mapProjVoid = Constr 0 [List [emptyListPairArg], emptyMapRes, Constr 0 []]
      -- mapData (tag 38) budget: cpu = 68246, mem = 32
      mapProjBud = Constr 0 [List [emptyListPairArg], emptyMapRes, budgetD 68246 32]
      -- map_start_roots (progress 0 -> 1)
      msRootsIn = coreBoundD mapPre mapPost mapWitH 6 32 0 (Constr 0 [])
      msRootsOut = coreBoundD mapPre mapPost mapWitH 6 32 1 mapProjVoid
      msRootsBadPre = machineStateD 3 0 h01 emptyEnvRootM emptyContRootM 0 100 100
      msRootsBadIn = coreBoundD msRootsBadPre mapPost mapWitH 6 32 0 (Constr 0 [])
      msRootsBadOut = coreBoundD msRootsBadPre mapPost mapWitH 6 32 1 mapProjVoid
      -- map_start_budget (progress 1 -> 2)
      msBudIn = coreBoundD mapPre mapPost mapWitH 6 32 1 mapProjVoid
      msBudOut = coreBoundD mapPre mapPost mapWitH 6 32 2 mapProjBud
      msBudBadOut = coreBoundD mapPre mapPost mapWitH 6 32 2 (Constr 0 [List [emptyListPairArg], emptyMapRes, budgetD 68245 32])
      -- map_start_nodes (progress 2 -> 3)
      msNodesIn = coreBoundD mapPre mapPost mapWitH 6 32 2 mapProjBud
      msNodesOut = coreBoundD mapPre mapPost mapWitH 6 32 3 mapProjBud
      msNodesBadPost = machineStateD 8 0 h02 emptyEnvRootM emptyContRootM 0 100 100
      msNodesBadIn = coreBoundD mapPre msNodesBadPost mapWitH 6 32 2 mapProjBud
      msNodesBadOut = coreBoundD mapPre msNodesBadPost mapWitH 6 32 3 mapProjBud

      -- 7-8. Builtin type-failure pipeline (group 10, arm 39: Lambda passed to addInteger tag 0)
      rtLam = Constr 2 [B h02, B emptyEnvRootM]
      rtInt1 = Constr 0 [witnessD TInt (I 1)]
      (tfArgsR, tfArgsC) = argsRoot [lambdaValH h02 emptyEnvRootM, inlineConstRoot TInt (I 1)]
      tfPre = machineStateD 3 0 (builtinValH 0 0 tfArgsC tfArgsR) emptyEnvRootM h01 0 100 100
      tfPost = exactStateModel tfPre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 0 0
      tfWit = Constr 39 [I 0, List [rtLam, rtInt1]]
      tfWitH = blake (serialiseD tfWit)
      -- type_failure_roots (progress 0 -> 1)
      tfRootsIn = coreBoundD tfPre tfPost tfWitH 10 39 0 (Constr 0 [])
      tfRootsOut = coreBoundD tfPre tfPost tfWitH 10 39 1 (Constr 0 [])
      tfRootsBadPost = exactStateModel tfPre 5 errorTermRootM emptyEnvRootM emptyContRootM 7 1 0
      tfRootsBadIn = coreBoundD tfPre tfRootsBadPost tfWitH 10 39 0 (Constr 0 [])
      tfRootsBadOut = coreBoundD tfPre tfRootsBadPost tfWitH 10 39 1 (Constr 0 [])
      -- type_failure_kinds (progress 1 -> 2)
      tfKindsIn = coreBoundD tfPre tfPost tfWitH 10 39 1 (Constr 0 [])
      tfKindsOut = coreBoundD tfPre tfPost tfWitH 10 39 2 (Constr 0 [])
      -- Well-typed addInteger(1, 1) must be REJECTED by type_failure_kinds!
      tfWellTypedWit = Constr 39 [I 0, List [rtInt1, rtInt1]]
      tfWellTypedIn = coreBoundD tfPre tfPost (blake (serialiseD tfWellTypedWit)) 10 39 1 (Constr 0 [])
      tfWellTypedOut = coreBoundD tfPre tfPost (blake (serialiseD tfWellTypedWit)) 10 39 2 (Constr 0 [])
   in [ cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_bls_budget.main"
          params2
          (CoreScenario [] settleHash blsBudIn blsBudOut (continueRed (verifyArm 0 0 blsWit)) True)
          [ Case "off-by-one finalVerify CPU rejected" params2 (spendingContext (mkCoreTx [] settleHash blsBudBadIn blsBudBadOut (continueRed (verifyArm 0 0 blsWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_bls_roots.main"
          params2
          (CoreScenario [] settleHash blsRootsIn blsRootsOut (continueRed (verifyArm 0 0 blsWit)) True)
          [ Case "mismatched left expression root rejected" params2 (spendingContext (mkCoreTx [] settleHash blsRootsBadIn blsRootsBadOut (continueRed (verifyArm 0 0 blsRootsBadWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_bls_final.main"
          params2
          (CoreScenario [] settleHash blsFinIn blsFinOut (continueRed (verifyArm 0 0 blsWit)) True)
          [ Case "wrong pairing verdict (False instead of True) rejected" params2 (spendingContext (mkCoreTx [] settleHash blsFinBadIn blsFinBadOut (continueRed (verifyArm 0 0 blsFinBadWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_map_start_roots.main"
          params2
          (CoreScenario [] settleHash msRootsIn msRootsOut (continueRed (verifyArm 0 0 mapWit)) True)
          [ Case "mismatched pre.focus_root rejected" params2 (spendingContext (mkCoreTx [] settleHash msRootsBadIn msRootsBadOut (continueRed (verifyArm 0 0 mapWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_map_start_budget.main"
          params2
          (CoreScenario [] settleHash msBudIn msBudOut (continueRed (verifyArm 0 0 mapWit)) True)
          [ Case "wrong projected budget rejected" params2 (spendingContext (mkCoreTx [] settleHash msBudIn msBudBadOut (continueRed (verifyArm 0 0 mapWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_map_start_nodes.main"
          params2
          (CoreScenario [] settleHash msNodesIn msNodesOut (continueRed (verifyArm 0 0 mapWit)) True)
          [ Case "wrong post control hash rejected" params2 (spendingContext (mkCoreTx [] settleHash msNodesBadIn msNodesBadOut (continueRed (verifyArm 0 0 mapWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_type_failure_roots.main"
          params2
          (CoreScenario [] settleHash tfRootsIn tfRootsOut (continueRed (verifyArm 0 0 tfWit)) True)
          [ Case "non-zero halt CPU delta rejected" params2 (spendingContext (mkCoreTx [] settleHash tfRootsBadIn tfRootsBadOut (continueRed (verifyArm 0 0 tfWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_type_failure_kinds.main"
          params2
          (CoreScenario [] settleHash tfKindsIn tfKindsOut (continueRed (verifyArm 0 0 tfWit)) True)
          [ Case "well-typed addInteger arguments rejected" params2 (spendingContext (mkCoreTx [] settleHash tfWellTypedIn tfWellTypedOut (continueRed (verifyArm 0 0 tfWellTypedWit))) ownRefV3) Reject
          ]
      ]

-- Direct, Failure, PV11 & Builtin Roots/Budget (9 validators) ------------------

builtinTests :: Ledger -> [TestTree]
builtinTests ledger =
  let h01 = h32 1

      -- 9. cek_core_direct_scalar (group 3, arm 30, progress 2: addInteger 1 + 128 = 129)
      addArgs = [intV 1, intV 128]
      addRes = intV 129
      addWit = Constr 30 [I 0, List addArgs, addRes]
      addWitH = blake (serialiseD addWit)
      (addArgsR, addArgsC) = argsRoot [inlineConstRoot TInt (I 1), inlineConstRoot TInt (I 128)]
      addBuiltinR = builtinValH 0 0 addArgsC addArgsR
      addResR = inlineConstRoot TInt (I 129)
      addPre = machineStateD 3 0 addBuiltinR emptyEnvRootM emptyContRootM 0 100 100
      -- addInteger sizes [1, 1]: cpu = 100788 + 420 = 101208, mem = 2
      addPost = machineStateD 1 0 addResR emptyEnvRootM emptyContRootM 0 (100 + 101208) 102
      addRootsD = Constr 0 [B addArgsR, I addArgsC, B addResR, B addBuiltinR]
      dsIn = coreBoundD addPre addPost addWitH 3 30 2 addRootsD
      dsOut = coreBoundD addPre addPost addWitH 3 30 3 addRootsD
      addBadWit = Constr 30 [I 0, List addArgs, intV 130]
      dsBadIn = coreBoundD addPre addPost (blake (serialiseD addBadWit)) 3 30 2 addRootsD
      dsBadOut = coreBoundD addPre addPost (blake (serialiseD addBadWit)) 3 30 3 addRootsD

      -- 10. cek_core_direct_structured (group 4, arm 30, progress 2: fstPair (1, True) = 1)
      fstArgs = [pairV TInt TBool (I 1) (boolD True)]
      fstRes = intV 1
      fstWit = Constr 30 [I 29, List fstArgs, fstRes]
      fstWitH = blake (serialiseD fstWit)
      fstIn = coreBoundD preMachineStateD preMachineStateD fstWitH 4 30 2 (Constr 0 [])
      fstOut = coreBoundD preMachineStateD preMachineStateD fstWitH 4 30 3 (Constr 0 [])
      fstBadWit = Constr 30 [I 29, List fstArgs, intV 2]
      fstBadIn = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD fstBadWit)) 4 30 2 (Constr 0 [])
      fstBadOut = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD fstBadWit)) 4 30 3 (Constr 0 [])

      -- 11. cek_core_failure_known (group 9, arm 38, progress 0: divideInteger 1 / 0)
      div0Args = [intV 1, intV 0]
      (div0ArgsR, div0ArgsC) = argsRoot [inlineConstRoot TInt (I 1), inlineConstRoot TInt (I 0)]
      div0Pre = machineStateD 3 0 (builtinValH 3 0 div0ArgsC div0ArgsR) emptyEnvRootM h01 0 100 100
      div0Post = machineStateD 5 0 errorTermRootM emptyEnvRootM emptyContRootM 7 (100 + 132341) 101
      div0Wit = Constr 38 [I 3, List div0Args]
      div0WitH = blake (serialiseD div0Wit)
      fkIn = coreBoundD div0Pre div0Post div0WitH 9 38 0 (Constr 0 [])
      fkOut = coreBoundD div0Pre div0Post div0WitH 9 38 1 (Constr 0 [])
      -- Non-failing divideInteger 1 / 1 rejected
      div1Args = [intV 1, intV 1]
      (div1ArgsR, div1ArgsC) = argsRoot [inlineConstRoot TInt (I 1), inlineConstRoot TInt (I 1)]
      div1Pre = machineStateD 3 0 (builtinValH 3 0 div1ArgsC div1ArgsR) emptyEnvRootM h01 0 100 100
      div1Wit = Constr 38 [I 3, List div1Args]
      fkBadIn = coreBoundD div1Pre div0Post (blake (serialiseD div1Wit)) 9 38 0 (Constr 0 [])
      fkBadOut = coreBoundD div1Pre div0Post (blake (serialiseD div1Wit)) 9 38 1 (Constr 0 [])

      -- 12. cek_core_failure_bls_uncompress (group 12, arm 38, progress 0: G1_uncompress bad 2B)
      uncArgs = [bytesV "\x01\x02"]
      (uncArgsR, uncArgsC) = argsRoot [inlineConstRoot TBytes (B "\x01\x02")]
      uncPre = machineStateD 3 0 (builtinValH 59 0 uncArgsC uncArgsR) emptyEnvRootM h01 0 100 100
      uncPost = machineStateD 5 0 errorTermRootM emptyEnvRootM emptyContRootM 7 100 100
      uncWit = Constr 38 [I 59, List uncArgs]
      uncWitH = blake (serialiseD uncWit)
      fbuIn = coreBoundD uncPre uncPost uncWitH 12 38 0 (Constr 0 [])
      fbuOut = coreBoundD uncPre uncPost uncWitH 12 38 1 (Constr 0 [])
      -- Valid 48-byte G1 generator must be REJECTED by uncompress failure!
      uncOkArgs = [bytesV g1GenBS]
      (uncOkArgsR, uncOkArgsC) = argsRoot [inlineConstRoot TBytes (B g1GenBS)]
      uncOkPre = machineStateD 3 0 (builtinValH 59 0 uncOkArgsC uncOkArgsR) emptyEnvRootM h01 0 100 100
      uncOkWit = Constr 38 [I 59, List uncOkArgs]
      fbuBadIn = coreBoundD uncOkPre uncPost (blake (serialiseD uncOkWit)) 12 38 0 (Constr 0 [])
      fbuBadOut = coreBoundD uncOkPre uncPost (blake (serialiseD uncOkWit)) 12 38 1 (Constr 0 [])

      -- 13. cek_core_failure_budget (NO group check, arm 38, progress 1)
      fbIn = coreBoundD div0Pre div0Post div0WitH 9 38 1 (Constr 0 [])
      fbOut = coreBoundD div0Pre div0Post div0WitH 9 38 2 (Constr 0 [])
      fbUncIn = coreBoundD uncPre uncPost uncWitH 12 38 1 (Constr 0 [])
      fbUncOut = coreBoundD uncPre uncPost uncWitH 12 38 2 (Constr 0 [])
      fbBadPost = machineStateD 5 0 errorTermRootM emptyEnvRootM emptyContRootM 7 (100 + 132340) 101
      fbBadIn = coreBoundD div0Pre fbBadPost div0WitH 9 38 1 (Constr 0 [])
      fbBadOut = coreBoundD div0Pre fbBadPost div0WitH 9 38 2 (Constr 0 [])

      -- 14 & 15. PV11 builtins (group 13 success dropList tag 88; group 14 failure expModInteger mod 0 tag 87)
      dropArgs = [intV 1, listV TInt [I 10, I 20]]
      dropRes = listV TInt [I 20]
      (dropArgsR, dropArgsC) = argsRoot [inlineConstRoot TInt (I 1), inlineConstRoot (TList TInt) (List [I 10, I 20])]
      dropBuiltinR = builtinValH 88 0 dropArgsC dropArgsR
      dropResR = inlineConstRoot (TList TInt) (List [I 20])
      dropPre = machineStateD 3 0 dropBuiltinR emptyEnvRootM emptyContRootM 0 100 100
      dropPost = machineStateD 1 0 dropResR emptyEnvRootM emptyContRootM 0 (100 + 118668) 104
      dropWit = Constr 30 [I 88, List dropArgs, dropRes]
      dropWitH = blake (serialiseD dropWit)
      dropRootsD = Constr 0 [B dropArgsR, I dropArgsC, B dropResR, B dropBuiltinR]
      -- PV11 failure: expModInteger(2, 3, 0) -> cpu = 891994, mem = 1
      expArgs = [intV 2, intV 3, intV 0]
      (expArgsR, expArgsC) = argsRoot [inlineConstRoot TInt (I 2), inlineConstRoot TInt (I 3), inlineConstRoot TInt (I 0)]
      expPre = machineStateD 3 0 (builtinValH 87 0 expArgsC expArgsR) emptyEnvRootM h01 0 100 100
      expPost = machineStateD 5 0 errorTermRootM emptyEnvRootM emptyContRootM 7 (100 + 891994) 101
      expWit = Constr 38 [I 87, List expArgs]
      expWitH = blake (serialiseD expWit)
      -- pv11_budget: success group 13 progress 1->2, failure group 14 progress 0->1
      pvBudSIn = coreBoundD dropPre dropPost dropWitH 13 30 1 dropRootsD
      pvBudSOut = coreBoundD dropPre dropPost dropWitH 13 30 2 dropRootsD
      pvBudFIn = coreBoundD expPre expPost expWitH 14 38 0 (Constr 0 [])
      pvBudFOut = coreBoundD expPre expPost expWitH 14 38 1 (Constr 0 [])
      pvBudBadPost = machineStateD 1 0 dropResR emptyEnvRootM emptyContRootM 0 (100 + 118667) 104
      pvBudBadIn = coreBoundD dropPre pvBudBadPost dropWitH 13 30 1 dropRootsD
      pvBudBadOut = coreBoundD dropPre pvBudBadPost dropWitH 13 30 2 dropRootsD
      -- pv11_semantics: success group 13 progress 2->3, failure group 14 progress 1->2
      pvSemSIn = coreBoundD dropPre dropPost dropWitH 13 30 2 dropRootsD
      pvSemSOut = coreBoundD dropPre dropPost dropWitH 13 30 3 dropRootsD
      pvSemFIn = coreBoundD expPre expPost expWitH 14 38 1 (Constr 0 [])
      pvSemFOut = coreBoundD expPre expPost expWitH 14 38 2 (Constr 0 [])
      dropBadWit = Constr 30 [I 88, List dropArgs, listV TInt [I 10]]
      pvSemBadIn = coreBoundD dropPre dropPost (blake (serialiseD dropBadWit)) 13 30 2 dropRootsD
      pvSemBadOut = coreBoundD dropPre dropPost (blake (serialiseD dropBadWit)) 13 30 3 dropRootsD

      -- 16. cek_core_builtin_roots (progress 0->1: direct arm 30 [groups 3,4,13] & semantic arm 31 [group 5])
      brDirIn = coreBoundD addPre addPost addWitH 3 30 0 (Constr 0 [])
      brDirOut = coreBoundD addPre addPost addWitH 3 30 1 addRootsD
      -- Semantic arm 31 (equalsData on two inline ints -> compacted arguments in SemanticArguments!)
      semEqRawArgs = [dataV (I 1), dataV (I 1)]
      semEqCompArgs = [semDataV (intSum 1), semDataV (intSum 1)]
      (semEqAR, semEqAC) = argsRoot [semConstRoot (tyCbor TData) (intSum 1) (sumMem (intSum 1)), semConstRoot (tyCbor TData) (intSum 1) (sumMem (intSum 1))]
      semEqBuiltinR = builtinValH 47 0 semEqAC semEqAR
      semEqPre = machineStateD 3 0 semEqBuiltinR emptyEnvRootM emptyContRootM 0 100 100
      semEqWit = builtinSuccessWitD 47 semEqRawArgs (boolV True) noMaterialD
      semEqWitH = blake (serialiseD semEqWit)
      semEqArgsD = semanticArgsD semEqAR semEqAC semEqBuiltinR semEqCompArgs
      brSemIn = coreBoundD semEqPre semEqPre semEqWitH 5 31 0 (Constr 0 [])
      brSemOut = coreBoundD semEqPre semEqPre semEqWitH 5 31 1 semEqArgsD
      -- Direct PV11 (arm 30, group 13) accepted in builtin_roots
      brPv11In = coreBoundD dropPre dropPost dropWitH 13 30 0 (Constr 0 [])
      brPv11Out = coreBoundD dropPre dropPost dropWitH 13 30 1 dropRootsD
      -- Reject: wrong pre.mode (mode_compute instead of mode_builtin)
      brBadPre = machineStateD 0 0 addBuiltinR emptyEnvRootM emptyContRootM 0 100 100
      brBadIn = coreBoundD brBadPre addPost addWitH 3 30 0 (Constr 0 [])
      brBadOut = coreBoundD brBadPre addPost addWitH 3 30 1 addRootsD

      -- 17. cek_core_builtin_budget (param 0 = List<ScriptHash> indexed by semantic_group [0..12], param 1 = threadPolicy)
      semHashesBS = [BS.replicate 28 (0xc0 + fromIntegral i) | i <- [0 .. 12 :: Int]]
      semHashAt i = ScriptHash (toBuiltin (semHashesBS !! i))
      paramsBudget = [List (map B semHashesBS), B threadPolicyBS]
      -- Direct arm 30 (group 3, progress 1->2 -> index 0)
      bbDirIn = coreBoundD addPre addPost addWitH 3 30 1 addRootsD
      bbDirOut = coreBoundD addPre addPost addWitH 3 30 2 addRootsD
      bbDirBadPost = machineStateD 1 0 addResR emptyEnvRootM emptyContRootM 0 (100 + 101207) 102
      bbDirBadIn = coreBoundD addPre bbDirBadPost addWitH 3 30 1 addRootsD
      bbDirBadOut = coreBoundD addPre bbDirBadPost addWitH 3 30 2 addRootsD
      -- Semantic arm 31 (equalsData tag 47 -> semantic_group 6, progress 2->3 -> index 6)
      -- equalsData sizes [5, 5]: cpu = 898148 + 5 * 27279 = 1034543, mem = 1
      semEqResC = boolResultModel True
      semEqResR = inlineConstRoot TBool (boolD True)
      semEqPost = machineStateD 1 0 semEqResR emptyEnvRootM emptyContRootM 0 (100 + 1034543) 101
      semEqRootsF = semanticRootsOf semEqAR semEqAC semEqResR semEqBuiltinR semEqCompArgs semEqResC
      bbSemIn = coreBoundD semEqPre semEqPost semEqWitH 5 31 2 semEqRootsF
      bbSemOut = coreBoundD semEqPre semEqPost semEqWitH 5 31 3 semEqRootsF
      -- Semantic writeBits (arm 31, tag 80 -> semantic_group 12, skips budget/post check!)
      wbArgs = [semanticBytesVal "\x00" False, indicesSemanticVal [0], boolResultModel True]
      wbRes = semanticBytesVal "\x01" False
      wbWit = builtinSuccessWitD 80 wbArgs wbRes (Constr 0 [])
      wbWitH = blake (serialiseD wbWit)
      wbRootsF = semanticRootsOf (h32 0x11) 3 (h32 0x22) (h32 0x33) wbArgs wbRes
      bbWbIn = coreBoundD semEqPre semEqPre wbWitH 5 31 2 wbRootsF
      bbWbOut = coreBoundD semEqPre semEqPre wbWitH 5 31 3 wbRootsF
   in [ cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_direct_scalar.main"
          params2
          (CoreScenario [] settleHash dsIn dsOut (continueRed (verifyArm 0 0 addWit)) True)
          [ Case "wrong addInteger result (130) rejected" params2 (spendingContext (mkCoreTx [] settleHash dsBadIn dsBadOut (continueRed (verifyArm 0 0 addBadWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_direct_structured.main"
          params2
          (CoreScenario [] settleHash fstIn fstOut (continueRed (verifyArm 0 0 fstWit)) True)
          [ Case "wrong fstPair result (2) rejected" params2 (spendingContext (mkCoreTx [] settleHash fstBadIn fstBadOut (continueRed (verifyArm 0 0 fstBadWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_failure_known.main"
          params2
          (CoreScenario [] settleHash fkIn fkOut (continueRed (verifyArm 0 0 div0Wit)) True)
          [ Case "non-failing divideInteger 1/1 rejected" params2 (spendingContext (mkCoreTx [] settleHash fkBadIn fkBadOut (continueRed (verifyArm 0 0 div1Wit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_failure_bls_uncompress.main"
          params2
          (CoreScenario [] settleHash fbuIn fbuOut (continueRed (verifyArm 0 0 uncWit)) True)
          [ Case "valid compressed G1 generator rejected" params2 (spendingContext (mkCoreTx [] settleHash fbuBadIn fbuBadOut (continueRed (verifyArm 0 0 uncOkWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_failure_budget.main"
          params2
          (CoreScenario [] settleHash fbIn fbOut (continueRed (verifyArm 0 0 div0Wit)) False)
          [ Case "group 12 uncompress bad-length (0, 0) accepted" params2 (spendingContext (mkCoreTx [] settleHash fbUncIn fbUncOut (continueRed (verifyArm 0 0 uncWit))) ownRefV3) Accept
          , Case "off-by-one failure CPU budget rejected" params2 (spendingContext (mkCoreTx [] settleHash fbBadIn fbBadOut (continueRed (verifyArm 0 0 div0Wit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_pv11_budget.main"
          params2
          (CoreScenario [] settleHash pvBudSIn pvBudSOut (continueRed (verifyArm 0 0 dropWit)) True)
          [ Case "group 14 failure (expModInteger mod 0) accepted" params2 (spendingContext (mkCoreTx [] settleHash pvBudFIn pvBudFOut (continueRed (verifyArm 0 0 expWit))) ownRefV3) Accept
          , Case "off-by-one dropList CPU rejected" params2 (spendingContext (mkCoreTx [] settleHash pvBudBadIn pvBudBadOut (continueRed (verifyArm 0 0 dropWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_pv11_semantics.main"
          params2
          (CoreScenario [] settleHash pvSemSIn pvSemSOut (continueRed (verifyArm 0 0 dropWit)) True)
          [ Case "group 14 failure (expModInteger mod 0) accepted" params2 (spendingContext (mkCoreTx [] settleHash pvSemFIn pvSemFOut (continueRed (verifyArm 0 0 expWit))) ownRefV3) Accept
          , Case "wrong dropList result rejected" params2 (spendingContext (mkCoreTx [] settleHash pvSemBadIn pvSemBadOut (continueRed (verifyArm 0 0 dropBadWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_builtin_roots.main"
          params2
          (CoreScenario [] settleHash brDirIn brDirOut (continueRed (verifyArm 0 0 addWit)) True)
          [ Case "semantic arm 31 (group 5) compacts arguments into SemanticArguments" params2 (spendingContext (mkCoreTx [] settleHash brSemIn brSemOut (continueRed (verifyArm 0 0 semEqWit))) ownRefV3) Accept
          , Case "direct PV11 arm 30 (group 13) accepted" params2 (spendingContext (mkCoreTx [] settleHash brPv11In brPv11Out (continueRed (verifyArm 0 0 dropWit))) ownRefV3) Accept
          , Case "wrong pre.mode rejected" params2 (spendingContext (mkCoreTx [] settleHash brBadIn brBadOut (continueRed (verifyArm 0 0 addWit))) ownRefV3) Reject
          ]
      , cekValidatorPortSuite
          ledger
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          paramsBudget
          (CoreScenario [] (semHashAt 0) bbDirIn bbDirOut (continueRed (verifyArm 0 0 addWit)) True)
          [ Case "semantic arm 31 (equalsData tag 47) routes to semantic_group 6" paramsBudget (spendingContext (mkCoreTx [] (semHashAt 6) bbSemIn bbSemOut (continueRed (verifyArm 0 0 semEqWit))) ownRefV3) Accept
          , Case "semantic arm 31 writeBits (tag 80) skips budget and routes to semantic_group 12" paramsBudget (spendingContext (mkCoreTx [] (semHashAt 12) bbWbIn bbWbOut (continueRed (verifyArm 0 0 wbWit))) ownRefV3) Accept
          , Case "off-by-one direct addInteger CPU rejected" paramsBudget (spendingContext (mkCoreTx [] (semHashAt 0) bbDirBadIn bbDirBadOut (continueRed (verifyArm 0 0 addWit))) ownRefV3) Reject
          ]
      ]

-- Direct Plutarch tests for 6a (20-leaf BLS) & 6b-Part1 (builtin_budget) -------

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

g1Times :: Int -> Builtins.BuiltinBLS12_381_G1_Element -> Builtins.BuiltinBLS12_381_G1_Element
g1Times 1 p = p
g1Times n p =
  let half = g1Times (n `div` 2) p
      dbl = Builtins.bls12_381_G1_add half half
   in if even n then dbl else Builtins.bls12_381_G1_add dbl p

mkBlsTree :: Int -> Data -> ByteString -> (Data, ByteString)
mkBlsTree 1 leafD leafR = (leafD, leafR)
mkBlsTree n leafD leafR =
  let lCount = n `div` 2
      (lD, lR) = mkBlsTree lCount leafD leafR
      (rD, rR) = mkBlsTree (n - lCount) leafD leafR
   in (Constr 1 [lD, rD], blsExprHash 1 lR rR)

phase4ExtensionTests :: [TestTree]
phase4ExtensionTests =
  let -- 6a: 12-leaf & 18-leaf BLS finalVerify (+ 21-leaf reject)
      g1GenEl = Builtins.bls12_381_G1_uncompress (Builtins.toBuiltin g1GenBS)
      g1MulWitAndRoot k =
        let bs = Builtins.fromBuiltin (Builtins.bls12_381_G1_compress (g1Times k g1GenEl))
            w = Constr 0 [B (hexBS "9f09ff"), B (serialiseD (B bs))]
            s = bytesSum 48 (flatRootModel bs)
            r = constantHash (chunkRootModel (hexBS "9f09ff")) (sumRoot s) (sumCbor s) (sumRoot s) 18
         in (w, r)

      mlLeaf = Constr 0 [g1GenWit, g2GenWit]
      mlLeafR = blsExprHash 0 g1GenRoot g2GenRoot

      mkBlsPairTx prog leftLeaves =
        let (lExpr, lRoot) = mkBlsTree leftLeaves mlLeaf mlLeafR
            (g1kWit, g1kRoot) = g1MulWitAndRoot leftLeaves
            rExpr = Constr 0 [g1kWit, g2GenWit]
            rRoot = blsExprHash 0 g1kRoot g2GenRoot
            (aR, aC) = argsRoot [blsMlValH lRoot, blsMlValH rRoot]
            pre = machineStateD 3 0 (builtinValH 70 0 aC aR) emptyEnvRootM emptyContRootM 0 100 100
            post = machineStateD 1 0 (inlineConstRoot TBool (boolD True)) emptyEnvRootM emptyContRootM 0 (100 + 333849714) 101
            wit = Constr 37 [B lRoot, B rRoot, lExpr, rExpr, boolV True]
            witH = blake (serialiseD wit)
            bIn = coreBoundD pre post witH 8 37 prog (Constr 0 [])
            bOut = coreBoundD pre post witH 8 37 (prog + 1) (Constr 0 [])
         in mkCoreTx [] settleHash bIn bOut (continueRed (verifyArm 0 0 wit))

      -- 6b-Part1: cek_core_builtin_budget for tags 28, 32, 60, 67, 89, 90, 98 on >10KB SemanticConstantValues
      semHashesBS = [BS.replicate 28 (0xc0 + fromIntegral i) | i <- [0 .. 18 :: Int]]
      semHashAt i = ScriptHash (toBuiltin (semHashesBS !! i))
      paramsBudget = [List (map B semHashesBS), B threadPolicyBS]

      bigStr = BS.replicate 12000 0x61
      bigStrV = semV stringTypeCborM (sumToData (bytesSum 12000 (flatRootModel bigStr))) (12000 `div` 4)
      bigBs = BS.replicate 12000 0x2b
      bigBsSum = bytesSum 12000 (flatRootModel bigBs)
      bigBsV = semV bytesTypeCborM (sumToData bigBsSum) (sumMem bigBsSum - 4)
      dstShortV = semBytesV "midgard-bls-dst"
      g1HtgResV = semV "\x9f\x09\xff" (sumToData (bytesSum 48 (h32 0x41))) 18
      g2HtgResV = semV "\x9f\x0a\xff" (sumToData (bytesSum 96 (h32 0x42))) 36
      listBsTc = "\x9f\x05\x01\xff"
      emptyListBsV = semV listBsTc (sumToData (listSum emptyDataSeq)) 0
      oneListBsSeq = prependSeq bigBsSum emptyDataSeq
      oneListBsV = semV listBsTc (sumToData (listSum oneListBsSeq)) (sumMem bigBsSum - 4)
      s42 = intSum 42
      seq2 = prependSeq bigBsSum (prependSeq s42 emptyDataSeq)
      arr2Sum = listSum seq2
      arr2V = semV "\x9f\x0c\x08\xff" (sumToData arr2Sum) 2
      list2V = semV "\x9f\x05\x08\xff" (sumToData arr2Sum) (seqMem seq2)
      (valMapSum, _, _) = mapSumAndNode [(bigBsSum, s42)]
      bigValV = semV "\x9f\x0d\xff" (sumToData valMapSum) 500
      bigValDataV = semDataV valMapSum

      semRootOf (Constr 1 [B tc, Constr 0 [B r, I cl, I _], I mem]) = constantHash (chunkRootModel tc) r cl r mem
      semRootOf (Constr 2 [B r]) = r
      semRootOf _ = error "semRootOf"

      mkBudgetSemWithMatTx mat tag args res outSlot cpuDelta memDelta =
        let (aR, aC) = argsRoot (map semRootOf args)
            bR = builtinValH tag 0 aC aR
            rR = semRootOf res
            pre = machineStateD 3 0 bR emptyEnvRootM emptyContRootM 0 100 100
            post = machineStateD 1 0 rR emptyEnvRootM emptyContRootM 0 (100 + cpuDelta) (100 + memDelta)
            wit = builtinSuccessWitD tag args res mat
            witH = blake (serialiseD wit)
            facts = semanticRootsOf aR aC rR bR args res
            bIn = coreBoundD pre post witH 5 31 2 facts
            bOut = coreBoundD pre post witH 5 31 3 facts
         in mkCoreTx [] (semHashAt outSlot) bIn bOut (continueRed (verifyArm 0 0 wit))

      mkBudgetSemTx = mkBudgetSemWithMatTx noMaterialD

      opaqueVal = Constr 2 [B (h32 0x99)]
   in [ -- 6a: 12-leaf (12+1=13), 18-leaf (18+1=19), exact 20-leaf (19+1=20) BLS finalVerify + 21-leaf reject
        portCase
          "fraud_proofs/validation_trace/cek_core_bls_roots.main"
          "6a: 12-leaf left + 1-leaf right (13 total) accepted by cek_core_bls_roots"
          params2
          (mkBlsPairTx 1 12)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_bls_final.main"
          "6a: 12-leaf left + 1-leaf right (13 total) verified under L1 cap by cek_core_bls_final"
          params2
          (mkBlsPairTx 2 12)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_bls_roots.main"
          "6a: 18-leaf left + 1-leaf right (19 total) accepted by cek_core_bls_roots"
          params2
          (mkBlsPairTx 1 18)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_bls_final.main"
          "6a: 18-leaf left + 1-leaf right (19 total) verified under L1 cap by cek_core_bls_final"
          params2
          (mkBlsPairTx 2 18)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_bls_roots.main"
          "6a: 19-leaf left + 1-leaf right (20 total == cap) accepted by cek_core_bls_roots"
          params2
          (mkBlsPairTx 1 19)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_bls_final.main"
          "6a: 19-leaf left + 1-leaf right (20 total == cap) verified under L1 cap by cek_core_bls_final"
          params2
          (mkBlsPairTx 2 19)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_bls_roots.main"
          "6a: 20-leaf left + 1-leaf right (21 total > 20) rejected by cek_core_bls_roots"
          params2
          (mkBlsPairTx 1 20)
          False
      , -- 6b-Part1: cek_core_builtin_budget routing & exact costing for tags 28, 32, 60, 67, 89, 90, 98
        portCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "6b-Part1: trace (tag 28, >10KB string) routes to slot 3 with (59498, 32)"
          paramsBudget
          (mkBudgetSemTx 28 [bigStrV, opaqueVal] opaqueVal 3 59498 32)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "6b-Part1: G1_hashToGroup (tag 60, 12KB msg) routes to slot 7 (staged_bytes) with exact budget"
          paramsBudget
          (mkBudgetSemTx 60 [bigBsV, dstShortV] g1HtgResV 7 (52538055 + 1500 * 3756) 18)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "6b-Part1: G2_hashToGroup (tag 67, 12KB msg) routes to slot 7 (staged_bytes) with exact budget"
          paramsBudget
          (mkBudgetSemTx 67 [bigBsV, dstShortV] g2HtgResV 7 (166917843 + 1500 * 4307) 36)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "6b-Part1: G1_hashToGroup (tag 60) off-by-one CPU budget rejected"
          paramsBudget
          (mkBudgetSemTx 60 [bigBsV, dstShortV] g1HtgResV 7 (52538055 + 1500 * 3756 - 1) 18)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "6b-Part1: mkCons (tag 32) even with Constr 1 [] material routes O(1) to slot 1 (list_construct)"
          paramsBudget
          (mkBudgetSemWithMatTx (Constr 1 []) 32 [bigBsV, emptyListBsV] oneListBsV 1 72362 32)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "6b-Part1 neg: mkCons (tag 32) with Constr 1 [] routed to slot 18 (semantic_memory_loop) rejected"
          paramsBudget
          (mkBudgetSemWithMatTx (Constr 1 []) 32 [bigBsV, emptyListBsV] oneListBsV 18 72362 32)
          False
      , portCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "6b-Part1: lengthOfArray (tag 89, >10KB array) routes to slot 2 with (231883, 10)"
          paramsBudget
          (mkBudgetSemTx 89 [arr2V] (semIntV 2) 2 231883 10)
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "6b-Part1: listToArray (tag 90, >10KB list) routes to slot 2 with lin(1000, 24838, 7, 1, 2)"
          paramsBudget
          (mkBudgetSemTx 90 [list2V] arr2V 2 (1000 + 2 * 24838) (7 + 2))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "6b-Part1: valueData (tag 98, >10KB value, 500 entries) routes to slot 5 with lin(1000, 38159, 2, 22, 500)"
          paramsBudget
          (mkBudgetSemTx 98 [bigValV] bigValDataV 5 (1000 + 500 * 38159) (2 + 500 * 22))
          True
      , portCase
          "fraud_proofs/validation_trace/cek_core_builtin_budget.main"
          "6b-Part1: valueData (tag 98) off-by-one CPU budget rejected"
          paramsBudget
          (mkBudgetSemTx 98 [bigValV] bigValDataV 5 (1000 + 500 * 38159 - 1) (2 + 500 * 22))
          False
      ]
