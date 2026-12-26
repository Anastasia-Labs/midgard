{- | Validation-trace @NativeScripts@ validators (P104): ports all 4 blueprint
validators (8 handlers) under
@onchain/aiken/validators/fraud-proofs/validation-trace/@:

* @native_scripts_v1.main@ ('vtNativeScriptsV1')
* @native_scripts_terminal_semantic_v1.main@ ('vtNativeScriptsTerminalSemanticV1')
* @native_scripts_native_semantic_v1.main@ ('vtNativeScriptsNativeSemanticV1')
* @native_scripts_effectful_semantic_v1.main@ ('vtNativeScriptsEffectfulSemanticV1')

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/validation-trace-dispute/@ never decodes spend
redeemers for @native_scripts_*@. All 4 spend validators enforce D2 same-name
sibling-thread uniqueness via 'pcontinueValidationTrace' / 'pthreadInput'.
-}
module Midgard.FaultProof.ValidationTrace.NativeScriptsValidators (
  vtNativeScriptsV1,
  vtNativeScriptsTerminalSemanticV1,
  vtNativeScriptsNativeSemanticV1,
  vtNativeScriptsEffectfulSemanticV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationMachine.NativeScripts (
  auxNativeExecutionDescriptorWitness,
  pverifyNativeScriptsEffectfulFields,
  pverifyNativeScriptsNativeFields,
  pverifyNativeScriptsTerminalSemanticsV1,
 )
import Midgard.FaultProof.ValidationTrace.Core (phaseNativeScripts)
import Midgard.FaultProof.ValidationTrace.Resolution (
  prepareSelectedValidator,
  semanticWinningActionValidator,
 )
import Midgard.Lib.Data (
  pconstrFields,
  pconstrOf,
  pfieldsN,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (..))

{- | @fraud_proofs/validation_trace/native_scripts_v1.main@.

Parameters in blueprint order: @semantic_resolver_script_hashes@,
@computation_thread_policy_id@.
-}
vtNativeScriptsV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtNativeScriptsV1 env = prepareSelectedValidator env phaseNativeScripts

{- | @fraud_proofs/validation_trace/native_scripts_terminal_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@, @computation_thread_policy_id@.
-}
vtNativeScriptsTerminalSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtNativeScriptsTerminalSemanticV1 env =
  semanticWinningActionValidator env phaseNativeScripts $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (Constr 0 []))
          (\pre -> pverifyNativeScriptsTerminalSemanticsV1 # pre # transition)
      _ -> \_ -> error "pfieldsN 3 binds three fields"

{- | @fraud_proofs/validation_trace/native_scripts_native_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@, @computation_thread_policy_id@.
-}
vtNativeScriptsNativeSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtNativeScriptsNativeSemanticV1 env =
  semanticWinningActionValidator env phaseNativeScripts $ \action _ k ->
    pfieldsN 19 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, execIdxD, purpKindD, purpIdxD, scriptHashD, subjectD, purpSibsD, srcIdxD, origKindD, srcKeyD, scriptLenD, scriptCommD, srcSibsD, redLeafD, execSibsD, chunkProofD, signerPeaksD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          ( pconstrOf
              auxNativeExecutionDescriptorWitness
              [ execIdxD
              , pconstant (I 0)
              , purpKindD
              , purpIdxD
              , scriptHashD
              , subjectD
              , purpSibsD
              , srcIdxD
              , origKindD
              , srcKeyD
              , scriptLenD
              , scriptCommD
              , srcSibsD
              , redLeafD
              , execSibsD
              , pconstrOf 0 [chunkProofD]
              , signerPeaksD
              ]
          )
          ( \pre ->
              pverifyNativeScriptsNativeFields
                pre
                transition
                (pasInt # execIdxD)
                (pasInt # purpKindD)
                (pasInt # purpIdxD)
                (pasByteStr # scriptHashD)
                (pasByteStr # subjectD)
                (pasList # purpSibsD)
                (pasInt # srcIdxD)
                (pasInt # origKindD)
                (pasByteStr # srcKeyD)
                (pasInt # scriptLenD)
                (pasByteStr # scriptCommD)
                (pasList # srcSibsD)
                (pasByteStr # redLeafD)
                (pasList # execSibsD)
                chunkProofD
                (pasList # signerPeaksD)
          )
      _ -> \_ -> error "pfieldsN 19 binds nineteen fields"

{- | @fraud_proofs/validation_trace/native_scripts_effectful_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@, @computation_thread_policy_id@.
-}
vtNativeScriptsEffectfulSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtNativeScriptsEffectfulSemanticV1 env =
  semanticWinningActionValidator env phaseNativeScripts $ \action _ k ->
    pfieldsN 18 (pconstrFields action) $ \case
        [inIdxD, outIdxD, transition, execIdxD, langTagD, purpKindD, purpIdxD, scriptHashD, subjectD, purpSibsD, srcIdxD, origKindD, srcKeyD, scriptLenD, scriptCommD, srcSibsD, redLeafD, execSibsD] -> \_ ->
          k
            (pasInt # inIdxD)
            (pasInt # outIdxD)
            transition
            ( pconstrOf
                auxNativeExecutionDescriptorWitness
                [ execIdxD
                , langTagD
                , purpKindD
                , purpIdxD
                , scriptHashD
                , subjectD
                , purpSibsD
                , srcIdxD
                , origKindD
                , srcKeyD
                , scriptLenD
                , scriptCommD
                , srcSibsD
                , redLeafD
                , execSibsD
                , pconstant (Constr 1 [])
                , pconstant (List [])
                ]
            )
            ( \pre ->
                pverifyNativeScriptsEffectfulFields
                  pre
                  transition
                  (pasInt # execIdxD)
                  (pasInt # langTagD)
                  (pasInt # purpKindD)
                  (pasInt # purpIdxD)
                  (pasByteStr # scriptHashD)
                  (pasByteStr # subjectD)
                  (pasList # purpSibsD)
                  (pasInt # srcIdxD)
                  (pasInt # origKindD)
                  (pasByteStr # srcKeyD)
                  (pasInt # scriptLenD)
                  (pasByteStr # scriptCommD)
                  (pasList # srcSibsD)
                  (pasByteStr # redLeafD)
                  (pasList # execSibsD)
            )
        _ -> \_ -> error "pfieldsN 18 binds eighteen fields"
