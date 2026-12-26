{- | Validation-trace CEK core arm validators (P148, 4 validators / 8 handlers):

* @fraud_proofs/validation_trace/cek_core_arm_case_constant.main@ ('vtCekCoreArmCaseConstant')
* @fraud_proofs/validation_trace/cek_core_arm_compute.main@ ('vtCekCoreArmCompute')
* @fraud_proofs/validation_trace/cek_core_arm_machine.main@ ('vtCekCoreArmMachine')
* @fraud_proofs/validation_trace/cek_core_arm_map_conversion.main@ ('vtCekCoreArmMapConversion')

All four verify a core machine step at progress 0 and advance the computation
thread to @settle_script_hash@ via 'Midgard.Lib.Cek.SemanticChain.pcontinueCore'
(preserving D2 same-name sibling-thread uniqueness).
-}
module Midgard.FaultProof.ValidationTrace.CekCoreArm (
  vtCekCoreArmCaseConstant,
  vtCekCoreArmCompute,
  vtCekCoreArmMachine,
  vtCekCoreArmMapConversion,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationTrace.CekCoreCommon (
  pactionWitness,
  spendCore2Unpacked,
 )
import Midgard.Lib.Cek.Machine (pverifySemanticBuiltinControlStep)
import Midgard.Lib.Cek.Machine.Core (
  modeCompute,
  modeSemanticBuiltin,
  pverifyComputeStep,
  pverifyLookupStep,
 )
import Midgard.Lib.Cek.Machine.Return (
  pverifyReturnCaseConstant,
  verifyCaseApplyStep,
  verifyCaseSelectStep,
  verifyReturnStep,
 )
import Midgard.Lib.Cek.SemanticChain (pcontinueCoreUnpacked, pdecodeCompute)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstrFields,
  pfieldsN,
  pguard,
  pnoMore,
  (#&&),
 )
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @fraud_proofs/validation_trace/cek_core_arm_case_constant.main@.
Core group 11 (@ReturnCaseConstant@): like Aiken, does not check @bound.group@
or witness constructor tag because only group 11 routes here and @continue_core@
checks @witness_hash@.
-}
vtCekCoreArmCaseConstant :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreArmCaseConstant env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 2, 7] (pconstrFields bound) $ \case
    [pre, post, facts] ->
      pfieldsN 6 (pconstrFields (pactionWitness action)) $ \case
        [scrutinee, material, countD, branchesD, envD, tailD] -> \wMore ->
          pnoMore wMore $
            pguard
              ( pverifyReturnCaseConstant
                  # pre
                  # post
                  # scrutinee
                  # material
                  # (pasInt # countD)
                  # (pasByteStr # branchesD)
                  # (pasByteStr # envD)
                  # (pasByteStr # tailD)
              )
              $ pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 0 facts ownOutRef txFields
        _ -> \_ -> perror
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_arm_compute.main@ (core group 0).
vtCekCoreArmCompute :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreArmCompute env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 2, 5, 7] (pconstrFields bound) $ \case
    [pre, post, grpD, facts] ->
      pguard (pasInt # grpD #== 0) $
        plet (pdecodeCompute # pactionWitness action) $ \witness ->
          pguard (pasInt # pat 0 (pconstrFields pre) #== pconstant modeCompute #&& pverifyComputeStep # pre # post # witness) $
            pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 0 facts ownOutRef txFields
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_arm_machine.main@ (core group 1).
vtCekCoreArmMachine :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreArmMachine env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 2, 5, 7] (pconstrFields bound) $ \case
    [pre, post, grpD, facts] ->
      pguard (pasInt # grpD #== 1) $
        plet (pactionWitness action) $ \witness ->
          plet (pasInt # pat 0 (pconstrFields pre)) $ \mode ->
            pguard
              ( pcaseInt
                  mode
                  [ perror -- 0
                  , verifyReturnStep pre post witness -- 1: modeReturn
                  , pverifyLookupStep # pre # post # witness -- 2: modeLookup
                  , perror -- 3
                  , perror -- 4
                  , perror -- 5
                  , verifyCaseSelectStep pre post witness -- 6: modeCaseSelect
                  , verifyCaseApplyStep pre post witness -- 7: modeCaseApply
                  ]
              )
              $ pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 0 facts ownOutRef txFields
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_arm_map_conversion.main@ (core group 2).
vtCekCoreArmMapConversion :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreArmMapConversion env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 2, 5, 7] (pconstrFields bound) $ \case
    [pre, post, grpD, facts] ->
      pguard (pasInt # grpD #== 2) $
        pguard
          ( pasInt # pat 0 (pconstrFields pre) #== pconstant modeSemanticBuiltin
              #&& pverifySemanticBuiltinControlStep # pre # post # pactionWitness action
          )
          $ pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 0 facts ownOutRef txFields
    _ -> perror
