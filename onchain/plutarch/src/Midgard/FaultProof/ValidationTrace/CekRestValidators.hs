{-# LANGUAGE OverloadedStrings #-}

{- | Final 7 CEK validation-trace blueprint validators (14 handlers, all
@Env@-free; P098 + P153):

1. @fraud_proofs/validation_trace/cek_v1.main@ ('vtCekV1')
2. @fraud_proofs/validation_trace/cek_finish_semantic_v1.main@ ('vtCekFinishSemanticV1')
3. @fraud_proofs/validation_trace/cek_execution_selection_semantic_v1.main@ ('vtCekExecutionSelectionSemanticV1')
4. @fraud_proofs/validation_trace/cek_execution_selection_yields.authenticate@ ('vtCekExecutionSelectionAuthYieldV1')
5. @fraud_proofs/validation_trace/cek_execution_selection_yields.successor@ ('vtCekExecutionSelectionSuccYieldV1')
6. @fraud_proofs/validation_trace/cek_core_settle.main@ ('vtCekCoreSettleV1')
7. @fraud_proofs/validation_trace/cek_core_step_semantic_v1.main@ ('vtCekCoreStepSemanticV1')

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/validation-trace-dispute/@ and
@demo/midgard-fault-proofs/src/validation-cek-selection.ts@ only construct
spend redeemers and read/update output datums (@CoreBound@, @WinningResolution@,
@PreparedValidationResolutionStateV1@); they never decode spend redeemers. All
output datums match Aiken's wire layout byte for byte, all 5 spend validators
enforce D2 same-name sibling-thread uniqueness through
'pcontinueValidationTrace' / 'pthreadInput', and both yield withdrawals in
'vtCekExecutionSelectionSemanticV1' are strictly forced with 'pevaluated'.
-}
module Midgard.FaultProof.ValidationTrace.CekRestValidators (
  vtCekV1,
  vtCekFinishSemanticV1,
  vtCekExecutionSelectionSemanticV1,
  vtCekExecutionSelectionAuthYieldV1,
  vtCekExecutionSelectionSuccYieldV1,
  vtCekCoreSettleV1,
  vtCekCoreStepSemanticV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.Thread (Mover (..))
import Midgard.FaultProof.ValidationMachine.Cek (
  pauthenticateCekExecutionSelection,
  pverifyCekCoreFrame,
  pverifyCekCoreSuccessorRaw,
  pverifyCekExecutionSelectionSuccessor,
  pverifyCekFinishSemanticsV1,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPostResolve (
  CekWitnessControl (..),
  pcekControlIsCoreStepV1,
  pcekControlIsExecutionSelectionV1,
  pcekWitnessControlV1,
  pcekWitnessIsWellFormedV1Fast,
 )
import Midgard.FaultProof.ValidationTrace.Core (pconstrTag, phaseCek)
import Midgard.FaultProof.ValidationTrace.Resolution (
  pcontinueValidationTraceUnpacked,
  phashOneStepEvidence,
  ppreparedResolutionIsWellFormed,
  prepareSelectedValidator,
  pwinningResolution,
  pwithVtSpendUnpacked,
  semanticWinningActionValidator,
 )
import Midgard.FaultProof.ValidationTrace.Yields (prequireSemanticYieldV1)
import Midgard.Lib.Cek.SemanticChain (
  authenticateRole,
  pcoreGroupV2,
  pdecodeSelectionAuxiliary,
  puniqueSelectionDispatch,
  successorRole,
 )
import Midgard.Lib.Context (
  pindex,
  pscriptContext,
  purposeRewarding,
  txInputs,
  txRedeemers,
  txReferenceInputs,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcheck,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pnoMore,
  (#&&),
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Record (precordAt)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- 1. cek_v1.main --------------------------------------------------------------

{- | @fraud_proofs/validation_trace/cek_v1.main@.

Parameters in blueprint order: @semantic_resolver_script_hashes@,
@computation_thread_policy_id@.
-}
vtCekV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekV1 env = prepareSelectedValidator env phaseCek

-- 2. cek_finish_semantic_v1.main ----------------------------------------------

{- | @fraud_proofs/validation_trace/cek_finish_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtCekFinishSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekFinishSemanticV1 env =
  semanticWinningActionValidator env phaseCek $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (Constr 0 []))
          (\pre -> pverifyCekFinishSemanticsV1 # pre # transition)
      _ -> \_ -> perror

-- 3. cek_execution_selection_semantic_v1.main ---------------------------------

{- | @fraud_proofs/validation_trace/cek_execution_selection_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@, @reference_script_auth_policy_id@.
-}
vtCekExecutionSelectionSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtCekExecutionSelectionSemanticV1 env = plam $ \awardHashD threadPolicyD refAuthPolicyD ctx ->
  plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
    pwithVtSpendUnpacked threadPolicy ctx $ \txFields ownOutRef proverD expiryHeaderD state action ->
      pfieldsN 6 (pconstrFields action) $ \case
        [inIdxD, outIdxD, transition, auxiliary, yieldIdxsD, _] -> \_ ->
          pfieldsN 2 (pasList # yieldIdxsD) $ \case
            [authIdxD, succIdxD] -> \moreYields ->
              pnoMore moreYields $
                plet (pasByteStr # refAuthPolicyD) $ \policy ->
                  pcekWitnessControlV1 transition $ \cek ->
                    pcontinueValidationTraceUnpacked
                      env
                      Anyone
                      threadPolicy
                      proverD
                      expiryHeaderD
                      (pasInt # inIdxD)
                      (pasInt # outIdxD)
                      ownOutRef
                      txFields
                      $ \_ _ _ outHash outState ->
                        pats [1, 2] (pconstrFields state) $ \case
                          [resD, evHashD] ->
                            plet (pat 1 (pconstrFields resD)) $ \preState ->
                              ppreparedResolutionIsWellFormed # state
                                #&& pconstrTag (pat 7 (pconstrFields preState)) #== pconstant phaseCek
                                #&& phashOneStepEvidence transition auxiliary #== pasByteStr # evHashD
                                #&& pcekWitnessIsWellFormedV1Fast preState transition cek
                                #&& pcekControlIsExecutionSelectionV1 cek
                                #&& cek.cwcExecutionCpuLimit #== 0
                                #&& cek.cwcExecutionMemoryLimit #== 0
                                #&& cek.cwcProgramScriptHash #== pconstant ""
                                #&& pevaluated
                                  (prequireSemanticYieldV1 txFields policy (pconstant authenticateRole) (pasInt # authIdxD))
                                  ( pevaluated
                                      (prequireSemanticYieldV1 txFields policy (pconstant successorRole) (pasInt # succIdxD))
                                      (outHash #== pasByteStr # awardHashD #&& outState #== pwinningResolution)
                                  )
                          _ -> perror
            _ -> \_ -> perror
        _ -> \_ -> perror

-- 4. cek_execution_selection_yields.authenticate ------------------------------

{- | @fraud_proofs/validation_trace/cek_execution_selection_yields.authenticate@.

Parameters in blueprint order: @dispatcher_script_hash@.
-}
vtCekExecutionSelectionAuthYieldV1 :: Term s (PData :--> PData :--> PUnit)
vtCekExecutionSelectionAuthYieldV1 = plam $ \dispatcherHashD ctx ->
  pcheck $
    pscriptContext ctx $ \txFields _ purpose _ ->
      pguard (purpose #== pconstant purposeRewarding) $
        pats [txInputs, txRedeemers] txFields $ \case
          [inputsD, redeemersD] ->
            puniqueSelectionDispatch (pasByteStr # dispatcherHashD) (pasList # inputsD) (pasMap # redeemersD) $ \_ action _ ->
              pats [2, 3] (pconstrFields action) $ \case
                [transition, rawAux] ->
                  pcekWitnessControlV1 transition $ \cek ->
                    pauthenticateCekExecutionSelection
                      (pdecodeSelectionAuxiliary # rawAux)
                      cek.cwcControl
                      cek.cwcExecutionCursor
                _ -> perror
          _ -> perror

-- 5. cek_execution_selection_yields.successor ---------------------------------

{- | @fraud_proofs/validation_trace/cek_execution_selection_yields.successor@.

Parameters in blueprint order: @dispatcher_script_hash@,
@script_decode_policy_id@.
-}
vtCekExecutionSelectionSuccYieldV1 :: Term s (PData :--> PData :--> PData :--> PUnit)
vtCekExecutionSelectionSuccYieldV1 = plam $ \dispatcherHashD scriptDecodePolicyD ctx ->
  pcheck $
    pscriptContext ctx $ \txFields _ purpose _ ->
      pguard (purpose #== pconstant purposeRewarding) $
        pats [txInputs, txReferenceInputs, txRedeemers] txFields $ \case
          [inputsD, refInputsD, redeemersD] ->
            puniqueSelectionDispatch (pasByteStr # dispatcherHashD) (pasList # inputsD) (pasMap # redeemersD) $ \datumData action _ ->
              pconstr (pat 1 (pconstrFields datumData)) $ \sTag sFs ->
                pguard (sTag #== 0) $
                  plet (pat 1 (pconstrFields (pat 1 (pconstrFields (pat 0 sFs))))) $ \preState ->
                    pats [2, 3, 5] (pconstrFields action) $ \case
                      [transition, rawAux, recordRefIdxD] ->
                        plet (pdecodeSelectionAuxiliary # rawAux) $ \auxiliary ->
                          pevaluated auxiliary $
                            pcekWitnessControlV1 transition $ \cek ->
                              let runSucc =
                                    pverifyCekExecutionSelectionSuccessor
                                      preState
                                      transition
                                      auxiliary
                                      cek.cwcControl
                                      cek.cwcExecutionCursor
                                      cek.cwcCompletedCpu
                                      cek.cwcCompletedMemory
                               in precordAt
                                    (pasList # refInputsD)
                                    (pasInt # recordRefIdxD)
                                    (pasByteStr # scriptDecodePolicyD)
                                    (runSucc (pcon PNothing))
                                    (runSucc . pcon . PJust)
                      _ -> perror
          _ -> perror

-- 6. cek_core_settle.main -----------------------------------------------------

{- | @fraud_proofs/validation_trace/cek_core_settle.main@.

Parameters in blueprint order: @award_script_hash@, @arm_hop_counts@,
@computation_thread_policy_id@.
-}
vtCekCoreSettleV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtCekCoreSettleV1 env = plam $ \awardHashD armHopCountsD threadPolicyD ctx ->
  plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
    pwithVtSpendUnpacked threadPolicy ctx $ \txFields ownOutRef proverD expiryHeaderD bound action ->
      pfieldsN 4 (pconstrFields action) $ \case
        [inIdxD, outIdxD, transition, actionWitness] -> \_ ->
          pats [0, 1, 2, 3, 5, 6] (pconstrFields bound) $ \case
            [prepared, preD, postD, witnessHashD, groupD, progressD] ->
              plet (pasInt # (pindex # (pasInt # groupD) # (pasList # armHopCountsD))) $ \hops ->
                plet (pserialiseData # actionWitness) $ \awCbor ->
                  pguard
                    ( pasInt # progressD #== hops
                        #&& pblake2b_256 # awCbor #== pasByteStr # witnessHashD
                    )
                    $ pats [1, 2] (pconstrFields prepared)
                    $ \case
                      [resD, evHashD] ->
                        pguard
                          ( pblake2b_256
                              # ( ((pconstant "MidgardValidationOneStepEvidenceV1\x9f" <> (pserialiseData # transition)) <> (pconstant "\xd9\x05\x05\x9f\xd8\x79\x9f" <> (pserialiseData # preD)))
                                    <> (((pserialiseData # postD) <> awCbor) <> pconstant "\xff\xff\xff")
                                )
                              #== pasByteStr # evHashD
                          )
                          $ pguard (pverifyCekCoreSuccessorRaw # pat 1 (pconstrFields resD) # transition # postD)
                          $ pcontinueValidationTraceUnpacked
                            env
                            Anyone
                            threadPolicy
                            proverD
                            expiryHeaderD
                            (pasInt # inIdxD)
                            (pasInt # outIdxD)
                            ownOutRef
                            txFields
                            $ \_ _ _ outHash outState ->
                              outHash #== pasByteStr # awardHashD #&& outState #== pwinningResolution
                      _ -> perror
            _ -> perror
        _ -> \_ -> perror

-- 7. cek_core_step_semantic_v1.main -------------------------------------------

{- | @fraud_proofs/validation_trace/cek_core_step_semantic_v1.main@.

Parameters in blueprint order: @arm_script_hashes@,
@computation_thread_policy_id@.
-}
vtCekCoreStepSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStepSemanticV1 env = plam $ \armHashesD threadPolicyD ctx ->
  plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
    pwithVtSpendUnpacked threadPolicy ctx $ \txFields ownOutRef proverD expiryHeaderD prepared action ->
      pfieldsN 4 (pconstrFields action) $ \case
        [inIdxD, outIdxD, transition, stepD] -> \_ ->
          pconstr stepD $ \sTag sFs ->
            pguard (sTag #== 0) $
              pfieldsN 3 sFs $ \case
                [preD, postD, armWitness] -> \moreStep ->
                  pnoMore moreStep $
                    pats [1, 2] (pconstrFields prepared) $ \case
                      [resD, evHashD] ->
                        plet (pat 1 (pconstrFields resD)) $ \preState ->
                          plet (pconstrOf 12 [stepD]) $ \auxiliary ->
                            pcekWitnessControlV1 transition $ \cek ->
                              pguard
                                ( ppreparedResolutionIsWellFormed # prepared
                                    #&& pconstrTag (pat 7 (pconstrFields preState)) #== pconstant phaseCek
                                    #&& phashOneStepEvidence transition auxiliary #== pasByteStr # evHashD
                                    #&& pcekWitnessIsWellFormedV1Fast preState transition cek
                                    #&& pcekControlIsCoreStepV1 cek
                                    #&& cek.cwcContextControlCbor #== pconstant ""
                                    #&& pverifyCekCoreFrame preState preD postD cek
                                )
                                $ plet (pcoreGroupV2 # (pasInt # pat 0 (pconstrFields preD)) # armWitness)
                                $ \group ->
                                  plet (pasByteStr # (pindex # group # (pasList # armHashesD))) $ \nextHash ->
                                    plet
                                      ( pconstrOf
                                          0
                                          [ prepared
                                          , preD
                                          , postD
                                          , pB (pblake2b_256 # (pserialiseData # armWitness))
                                          , pI (pconstrTag armWitness)
                                          , pI group
                                          , pconstant (I 0)
                                          , pconstant (Constr 0 [])
                                          ]
                                      )
                                      $ \nextBound ->
                                        pcontinueValidationTraceUnpacked
                                          env
                                          ProverOnly
                                          threadPolicy
                                          proverD
                                          expiryHeaderD
                                          (pasInt # inIdxD)
                                          (pasInt # outIdxD)
                                          ownOutRef
                                          txFields
                                          $ \_ _ _ outHash outState ->
                                            outHash #== nextHash #&& outState #== nextBound
                      _ -> perror
                _ -> \_ -> perror
        _ -> \_ -> perror
