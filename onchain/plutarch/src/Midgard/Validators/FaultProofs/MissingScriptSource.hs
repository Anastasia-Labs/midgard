{- | The two steps of the missing-script-source fault proof: ports of
@onchain/aiken/validators/fraud-proofs/missing-script-source/family-entry.ak@
and @observed-decision.ak@, with
@onchain/aiken/lib/midgard/fraud-proofs/missing-script-source/{entry,observe}.ak@.

The shared source graph hands the family entry its binding. The prover takes
the observed route, through the shared purpose selection and source lookup to
the observed decision, or the claimed-only route; both end at claim start.
-}
module Midgard.Validators.FaultProofs.MissingScriptSource (
  missingScriptSourceFamilyEntry,
  missingScriptSourceObservedDecision,
) where

import Midgard.FaultProof.DirectScriptDerivation.Claim (pclaimedContext, pobservedContext)
import Midgard.FaultProof.Step (Move (..), indexedStep)
import Midgard.Lib.Data (pat, pcaseInt, pconstr, pconstrFields, pguard, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data (Data (Constr))

{- | @fraud_proofs/missing_script_source/family_entry.main@. Parameters, in
blueprint order: @purpose_select_hash@, @claim_start_hash@, @thread_policy@.

@Observe@ (0) moves the thread to the purpose selection with its
@BoundIndexV1@ unchanged. @Claim@ (1) needs a leaf rejected for
@ScriptSourceMissing@ and moves the thread to claim start with the
claimed-only context.
-}
missingScriptSourceFamilyEntry :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
missingScriptSourceFamilyEntry = plam $ \purposeSelect claimStart threadPolicy ->
  indexedStep threadPolicy [] $ \arm _ state move ->
    pcaseInt
      arm
      [ move.nextHash #== pasByteStr # purposeSelect #&& move.nextState #== state
      , move.nextHash #== pasByteStr # claimStart
          #&& pguard (pisScriptSourceMissing # state) (move.nextState #== pclaimedContext state)
      ]

{- | @expect Some(ScriptSourceMissing { .. }) =
bound.bound.subject.rejection_reason@ of a @BoundIndexV1@: the reason is
field 5 of the subject, and @ScriptSourceMissing@ is constructor 31 of
@RejectionReasonV1@.
-}
pisScriptSourceMissing :: Term s (PData :--> PBool)
pisScriptSourceMissing = phoistAcyclic $ plam $ \boundIndex ->
  pconstr (pat 5 (pconstrFields (pat 0 (pconstrFields (pat 0 (pconstrFields boundIndex)))))) $ \option optionFields ->
    option #== 0 #&& pconstr (pat 0 optionFields) (\reason _ -> reason #== 31)

{- | @fraud_proofs/missing_script_source/observed_decision.main@. Parameters,
in blueprint order: @claim_start_hash@, @thread_policy@.

The source lookup's @SourceSelectionV1@ found no source (@expect None =
authenticated.source@, field 1); the thread moves to claim start with the
decision @DecisionStateV1 { authenticated, redeemer_missing: False }@.
-}
missingScriptSourceObservedDecision :: Term s (PData :--> PData :--> PData :--> PUnit)
missingScriptSourceObservedDecision = plam $ \claimStart threadPolicy ->
  indexedStep threadPolicy [] $ \_ _ authenticated move ->
    move.nextHash #== pasByteStr # claimStart
      #&& pguard
        (pconstr (pat 1 (pconstrFields authenticated)) (\source _ -> source #== 1))
        (move.nextState #== pobservedContext authenticated (pconstant @PData (Constr 0 [])))
