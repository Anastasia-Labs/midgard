{- | Validation-trace Phase-A core validators (P096, P094, P091): ports all 11
blueprint validators (22 handlers) under
@onchain/aiken/validators/fraud-proofs/validation-trace/@:

* P096 (@input_sets@, 3):
  * @input_sets_v1.main@ ('vtInputSetsV1')
  * @input_sets_empty_semantic_v1.main@ ('vtInputSetsEmptySemanticV1')
  * @input_sets_item_semantic_v1.main@ ('vtInputSetsItemSemanticV1')
* P094 (@signatures@, 5):
  * @signatures_v1.main@ ('vtSignaturesV1')
  * @signatures_address_item_semantic_v1.main@ ('vtSignaturesAddressItemSemanticV1')
  * @signatures_advance_semantic_v1.main@ ('vtSignaturesAdvanceSemanticV1')
  * @signatures_handoff_semantic_v1.main@ ('vtSignaturesHandoffSemanticV1')
  * @signatures_required_item_semantic_v1.main@ ('vtSignaturesRequiredItemSemanticV1')
* P091 (@phase_a_script_preconditions@, 3):
  * @phase_a_script_preconditions_v1.main@ ('vtPhaseAScriptPreconditionsV1')
  * @phase_a_script_preconditions_item_semantic_v1.main@ ('vtPhaseAScriptPreconditionsItemSemanticV1')
  * @phase_a_script_preconditions_semantic_v1.main@ ('vtPhaseAScriptPreconditionsSemanticV1')

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/validation-trace-dispute/@ builds transactions
and reads datums / auxiliary evidence only, never decoding spend redeemers. All
11 validators route through 'pcontinueValidationTrace' and enforce D2 same-name
sibling-thread uniqueness via 'pthreadInput'.
-}
module Midgard.FaultProof.ValidationTrace.PhaseACore (
  -- * P096: InputSets (3 validators)
  vtInputSetsV1,
  vtInputSetsEmptySemanticV1,
  vtInputSetsItemSemanticV1,

  -- * P094: Signatures (5 validators)
  vtSignaturesV1,
  vtSignaturesAddressItemSemanticV1,
  vtSignaturesAdvanceSemanticV1,
  vtSignaturesHandoffSemanticV1,
  vtSignaturesRequiredItemSemanticV1,

  -- * P091: PhaseAScriptPreconditions (3 validators)
  vtPhaseAScriptPreconditionsV1,
  vtPhaseAScriptPreconditionsItemSemanticV1,
  vtPhaseAScriptPreconditionsSemanticV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationMachine.CanonicalDecode (auxTransactionFieldItemWitness)
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.InputSets (
  pverifyInputSetsEmptySemanticsV1,
  pverifyInputSetsItemSemanticsV1,
 )
import Midgard.FaultProof.ValidationMachine.PhaseAScriptPreconditions (
  auxTransactionFieldChunkWitness,
  pverifyPhaseAScriptPreconditionsFinalizeSemanticsV1,
  pverifyPhaseAScriptPreconditionsItemSemanticsV1,
 )
import Midgard.FaultProof.ValidationMachine.Signatures (
  auxRequiredSignerItemWitness,
  pverifyRequiredSignerItemSemanticsV1,
  pverifySignatureAddressItemSemanticsV1,
  pverifySignaturesAdvanceSemanticsV1,
  pverifySignaturesHandoffSemanticsV1,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  phaseInputSets,
  phasePhaseAScriptPreconditions,
  phaseSignatures,
 )
import Midgard.FaultProof.ValidationTrace.Resolution (
  prepareSelectedValidator,
  semanticWinningActionValidator,
  semanticWinningActionValidator3,
 )
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pconstrFields,
  pconstrOf,
  pfieldsN,
 )
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (Constr))

-- Shared builders -------------------------------------------------------------

-- | 2-param @NoAuxiliaryWitness@ semantic winning validator.
noAuxSemanticValidator ::
  Env ->
  Integer ->
  (forall s. Term s (PData :--> PData :--> PBool)) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
noAuxSemanticValidator env expectedPhase verifyFn =
  semanticWinningActionValidator env expectedPhase $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (Constr 0 []))
          (\pre -> verifyFn # pre # transition)
      _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | 3-param semantic winning validator taking @(award_script_hash,
-- computation_thread_policy_id, field_preimage_certificate_policy_id)@.
doorSemanticValidator ::
  Env ->
  Integer ->
  ( forall s.
    Term s (PBuiltinList PData) ->
    MachineFieldDoor s ->
    (Term s PInteger -> Term s PInteger -> Term s PData -> Term s PData -> (Term s PData -> Term s PBool) -> Term s PBool) ->
    Term s PBool
  ) ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
doorSemanticValidator env expectedPhase runAction =
  semanticWinningActionValidator3 env expectedPhase $ \certPolicy action tx k ->
    runAction (pconstrFields action) (MachineFieldDoor (pasList # pat txReferenceInputs tx) certPolicy) k

-- | 3-param @TransactionFieldItemWitness { carriage }@ semantic validator.
fieldItemSemanticValidator ::
  Env ->
  Integer ->
  (forall s. MachineFieldDoor s -> Term s PData -> Term s PData -> Term s PData -> Term s PBool) ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
fieldItemSemanticValidator env expectedPhase verifyFn =
  doorSemanticValidator env expectedPhase $ \aFs door k ->
    pfieldsN 4 aFs $ \case
      [inIdxD, outIdxD, transition, carriage] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxTransactionFieldItemWitness [carriage])
          (\pre -> verifyFn door pre transition carriage)
      _ -> \_ -> error "pfieldsN 4 binds four fields"

-- P096: InputSets (3 validators) ----------------------------------------------

{- | @fraud_proofs/validation_trace/input_sets_v1.main@.

Parameters in blueprint order: @semantic_resolver_script_hashes@,
@computation_thread_policy_id@.
-}
vtInputSetsV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtInputSetsV1 env = prepareSelectedValidator env phaseInputSets

{- | @fraud_proofs/validation_trace/input_sets_empty_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtInputSetsEmptySemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtInputSetsEmptySemanticV1 env = noAuxSemanticValidator env phaseInputSets pverifyInputSetsEmptySemanticsV1

{- | @fraud_proofs/validation_trace/input_sets_item_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@, @field_preimage_certificate_policy_id@.
-}
vtInputSetsItemSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtInputSetsItemSemanticV1 env = fieldItemSemanticValidator env phaseInputSets pverifyInputSetsItemSemanticsV1

-- P094: Signatures (5 validators) ---------------------------------------------

{- | @fraud_proofs/validation_trace/signatures_v1.main@.

Parameters in blueprint order: @semantic_resolver_script_hashes@,
@computation_thread_policy_id@.
-}
vtSignaturesV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSignaturesV1 env = prepareSelectedValidator env phaseSignatures

{- | @fraud_proofs/validation_trace/signatures_address_item_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@, @field_preimage_certificate_policy_id@.
-}
vtSignaturesAddressItemSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtSignaturesAddressItemSemanticV1 env = fieldItemSemanticValidator env phaseSignatures pverifySignatureAddressItemSemanticsV1

{- | @fraud_proofs/validation_trace/signatures_advance_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtSignaturesAdvanceSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSignaturesAdvanceSemanticV1 env = noAuxSemanticValidator env phaseSignatures pverifySignaturesAdvanceSemanticsV1

{- | @fraud_proofs/validation_trace/signatures_handoff_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtSignaturesHandoffSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSignaturesHandoffSemanticV1 env = noAuxSemanticValidator env phaseSignatures pverifySignaturesHandoffSemanticsV1

{- | @fraud_proofs/validation_trace/signatures_required_item_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@, @field_preimage_certificate_policy_id@.
-}
vtSignaturesRequiredItemSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtSignaturesRequiredItemSemanticV1 env =
  doorSemanticValidator env phaseSignatures $ \aFs door k ->
    pfieldsN 5 aFs $ \case
      [inIdxD, outIdxD, transition, carriage, signerProof] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxRequiredSignerItemWitness [carriage, signerProof])
          (\pre -> pverifyRequiredSignerItemSemanticsV1 door pre transition carriage signerProof)
      _ -> \_ -> error "pfieldsN 5 binds five fields"

-- P091: PhaseAScriptPreconditions (3 validators) ------------------------------

{- | @fraud_proofs/validation_trace/phase_a_script_preconditions_v1.main@.

Parameters in blueprint order: @semantic_resolver_script_hashes@,
@computation_thread_policy_id@.
-}
vtPhaseAScriptPreconditionsV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseAScriptPreconditionsV1 env = prepareSelectedValidator env phasePhaseAScriptPreconditions

{- | @fraud_proofs/validation_trace/phase_a_script_preconditions_item_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@, @field_preimage_certificate_policy_id@.
-}
vtPhaseAScriptPreconditionsItemSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtPhaseAScriptPreconditionsItemSemanticV1 env =
  doorSemanticValidator env phasePhaseAScriptPreconditions $ \aFs door k ->
    pfieldsN 6 aFs $ \case
      [inIdxD, outIdxD, transition, fieldIdxD, itemIdxD, carriage] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxTransactionFieldChunkWitness [fieldIdxD, itemIdxD, carriage])
          (\pre -> pverifyPhaseAScriptPreconditionsItemSemanticsV1 door pre transition (pasInt # fieldIdxD) (pasInt # itemIdxD) carriage)
      _ -> \_ -> error "pfieldsN 6 binds six fields"

{- | @fraud_proofs/validation_trace/phase_a_script_preconditions_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtPhaseAScriptPreconditionsSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseAScriptPreconditionsSemanticV1 env = noAuxSemanticValidator env phasePhaseAScriptPreconditions pverifyPhaseAScriptPreconditionsFinalizeSemanticsV1
