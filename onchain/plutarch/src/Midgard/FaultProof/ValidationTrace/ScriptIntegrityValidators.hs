{- | Validation-trace ScriptIntegrity phase validators (P088): ports all five
validators under @onchain/aiken/validators/fraud-proofs/validation-trace/@:

* @script_integrity_v1.main@ ('vtScriptIntegrityV1'): prepares a
  @ScriptIntegrity@ one-step transition via 'prepareSelectedValidator'
* @script_integrity_authentication_semantic_v1.main@
  ('vtScriptIntegrityAuthenticationSemanticV1'): verifies stage 0 (control and
  proof-source authentication) to @award_v1@
* @script_integrity_compact_semantic_v1.main@
  ('vtScriptIntegrityCompactSemanticV1'): verifies stage 1 (compact CBOR hash
  extraction) to @award_v1@
* @script_integrity_witness_set_semantic_v1.main@
  ('vtScriptIntegrityWitnessSetSemanticV1'): verifies stage 2 (witness-set
  binding and redeemer witness hash extraction) to @award_v1@
* @script_integrity_finalize_semantic_v1.main@
  ('vtScriptIntegrityFinalizeSemanticV1'): verifies stage 3
  (@expected_script_integrity_hash@ check -> @Cek@ or
  @ScriptIntegrityHashMismatch@ rejection) to @award_v1@

Off-chain decoder audit: @demo/midgard-fault-proofs/src/validation-trace-dispute/@
reads datums and auxiliary evidence only, never spend redeemers. All five
validators enforce D2 same-name sibling-thread uniqueness via 'pthreadInput'.
-}
module Midgard.FaultProof.ValidationTrace.ScriptIntegrityValidators (
  vtScriptIntegrityV1,
  vtScriptIntegrityAuthenticationSemanticV1,
  vtScriptIntegrityCompactSemanticV1,
  vtScriptIntegrityWitnessSetSemanticV1,
  vtScriptIntegrityFinalizeSemanticV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationMachine.ScriptIntegrity (
  pverifyScriptIntegrityAuthentication,
  pverifyScriptIntegrityCompact,
  pverifyScriptIntegrityFinalize,
  pverifyScriptIntegrityStageSemanticsFast,
  pverifyScriptIntegrityWitnessSet,
 )
import Midgard.FaultProof.ValidationTrace.Core (phaseScriptIntegrity)
import Midgard.FaultProof.ValidationTrace.Resolution (
  prepareSelectedValidator,
  semanticWinningActionValidator,
 )
import Midgard.Lib.Data (pconstrFields, pfieldsN)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (Constr))

-- | Shared builder for @ScriptIntegrity@ @NoAuxiliaryWitness@ semantic winners.
siSemanticValidator ::
  Env ->
  (forall s. Term s (PData :--> PData :--> PData :--> PBool)) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
siSemanticValidator env verifyFn =
  semanticWinningActionValidator env phaseScriptIntegrity $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (Constr 0 []))
          (\pre -> pverifyScriptIntegrityStageSemanticsFast verifyFn pre transition)
      _ -> \_ -> error "pfieldsN 3 binds three fields"

{- | @fraud_proofs/validation_trace/script_integrity_v1.main@.

Parameters in blueprint order: @semantic_resolver_script_hashes@,
@computation_thread_policy_id@.
-}
vtScriptIntegrityV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtScriptIntegrityV1 env = prepareSelectedValidator env phaseScriptIntegrity

{- | @fraud_proofs/validation_trace/script_integrity_authentication_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtScriptIntegrityAuthenticationSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtScriptIntegrityAuthenticationSemanticV1 env = siSemanticValidator env pverifyScriptIntegrityAuthentication

{- | @fraud_proofs/validation_trace/script_integrity_compact_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtScriptIntegrityCompactSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtScriptIntegrityCompactSemanticV1 env = siSemanticValidator env pverifyScriptIntegrityCompact

{- | @fraud_proofs/validation_trace/script_integrity_witness_set_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtScriptIntegrityWitnessSetSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtScriptIntegrityWitnessSetSemanticV1 env = siSemanticValidator env pverifyScriptIntegrityWitnessSet

{- | @fraud_proofs/validation_trace/script_integrity_finalize_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtScriptIntegrityFinalizeSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtScriptIntegrityFinalizeSemanticV1 env = siSemanticValidator env pverifyScriptIntegrityFinalize
