{- | The adjudication of the direct purpose families: @convicts_v1@ of
@onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/claim-adjudicate.ak@
(lines 392-472) with what it reaches there: @observed_fault_v1@,
@leaf_admits_observed_v1@ and the three @claimed_*_is_false_v1@.

The state is @FinalStateV1 { context, claim }@, thread state the claim steps
wrote, read by position: the context's @BoundIndexV1@ down to the subject, its
@observed@ option and its @target@; of the claim (the predicate fact) its
constructor index, and its fields only where Aiken compares the whole fact
with a constant (@NotRequired@, @RedeemerOutOfRange@: exact).

@body_network_mismatch@ is not read. It changes only the phase of
@NetworkIdMismatch@ (2 or 8), and both phases admit the observed fault
identically: before the purpose phase, a leaf with a @NotRequired@ fact is
admitted (@claim-adjudicate.ak:334-336@), and in it @NetworkIdMismatch@ is
among the reasons admitted on the same condition (@:339-351@); against the
unused-redeemer audit, phase 2 precedes phase 8 and in phase 8 the reason has
no audit position, which admits it (@first-fault-v1.ak:762-770@). So
'pphaseOf' and 'pleafAdmitsLaterFault' are given false.

Obligations on the ports of the steps that write this state, which is read
here by position and not checked:

* O1. The subject is kept byte for byte from step 01; its reason option is
  exactly @Constr 1 []@ or @Constr 0 [reason]@.
* O2. The subject is field 0 of the @BoundV1@, the @BoundV1@ field 0 of the
  @BoundIndexV1@, and @network_order_context@ field 2 of the @BoundV1@.
* O3. @observed@ is exactly @None@ or @Some(Constr 0 [authenticated, Bool])@;
  the selection's coordinate is its field 2 as @Constr 0 [I kind, I index]@;
  @source@ is written by the source-lookup step as exactly @Constr 1 []@ or
  @Constr 0 [SourceV1]@, never an uncast copy of its redeemer's (otherwise
  this terminal can read a proven absence as a present source);
  @redeemer_missing@ is computed, not copied.
* O4. @target@ is exactly @Constr 0 []@ or @Constr 1 [I index, coordinate]@,
  the index from the unused-redeemer walk.
* O5. @claim@ is a constructor 0 to 8 as the claim steps compute it, and
  facts 0, 7 and 8 have no field.
* O6. The step datum's state is @Some(state)@ as @Constr 0 [state]@.
-}
module Midgard.FaultProof.DirectScriptDerivation.ClaimAdjudicate (
  pconvicts,
) where

import Midgard.FaultProof.FirstFault (
  LaterFaultPosition (..),
  PurposeCoordinate (..),
  PurposeFaultPosition (..),
  UnusedAuditPosition (..),
  pleafAdmitsLaterFault,
  pphaseOf,
  ppurposePositionPrecedesOrEquals,
 )
import Midgard.Lib.Data (pat, pcaseInt, pconstr, pconstrFields, pguard, pinvert, pisEmpty, pnonEmpty, pats, (#&&), (#/=), (#||))
import Plutarch.Prelude hiding ((#&&), (#||))

-- The adjudication ---------------------------------------------------------------

-- | The fact's constructor index, and whether it is that constructor exactly (no field).
data Fact s = Fact
  { tag :: Term s PInteger
  , bare :: Term s PBool
  }

{- | @convicts_v1@ of a @FinalStateV1@: by the target, @LeafPurpose@ (0) or
@RedeemerPointer { redeemer_index, coordinate }@.
-}
pconvicts :: Term s PData -> Term s PBool
pconvicts state =
  pnonEmpty (pconstrFields state) $ \context afterContext ->
    pconstr (pat 0 afterContext) $ \factTag factFields ->
      plet factTag $ \factTag ->
        let fact = Fact {tag = factTag, bare = pisEmpty factFields}
         in pats [0, 1, 2] (pconstrFields context) $ \case
              [boundIndex, observed, target] ->
                -- `context.bound.bound.subject`
                plet (pat 0 (pconstrFields (pat 0 (pconstrFields boundIndex)))) $ \subject ->
                  pconstr target $ \targetTag targetFields ->
                    pif
                      (targetTag #== 0)
                      (pleafPurposeConvicts subject observed fact)
                      (predeemerPointerConvicts subject fact (pasInt # pnonEmpty targetFields const))
              _ -> perror

{- | @leaf_purpose_convicts_v1@. An accepted leaf convicts on an observed
purpose fault, with the fact exactly @NotRequired@. A rejected leaf convicts,
with no observed route, when the fact refutes its own predicate; otherwise
when the observed route found a fault the leaf does not admit.
-}
pleafPurposeConvicts :: Term s PData -> Term s PData -> Fact s -> Term s PBool
pleafPurposeConvicts subject observed fact =
  pconstr (pat 5 (pconstrFields subject)) $ \option optionFields ->
    pconstr observed $ \observedTag observedFields ->
      pif
        (option #== 1)
        ( pguard
            (observedTag #== 0 #&& notRequired fact)
            (pobservedFault (pat 0 observedFields) (pconstant False) (\_ _ -> pconstant True))
        )
        ( pconstr (pat 0 optionFields) $ \reasonTag reasonFields ->
            pif
              (observedTag #== 1)
              (ppredicate reasonTag fact (pconstant False) (pconstant True) perror)
              ( pobservedFault (pat 0 observedFields) (pconstant False) $ \sourceAbsent selection ->
                  pobservedPosition sourceAbsent selection $ \position ->
                    pinvert (pleafAdmitsObserved reasonTag reasonFields position fact)
              )
        )

-- | @fact == NotRequired@: constructor 0, no field.
notRequired :: Fact s -> Term s PBool
notRequired fact = fact.tag #== 0 #&& fact.bare

{- | @observed_fault_v1@ of a @DecisionStateV1 { authenticated,
redeemer_missing }@: whether the observed route found a purpose fault, a
selection with no source or a source whose redeemer the scan did not find.
@some@ is given that the source is absent and the selection, for
'pobservedPosition'; otherwise the result is @none@.
-}
pobservedFault :: Term s PData -> Term s r -> (Term s PBool -> Term s PData -> Term s r) -> Term s r
pobservedFault decision none some =
  pnonEmpty (pconstrFields decision) $ \authenticated afterAuthenticated ->
    pnonEmpty (pconstrFields authenticated) $ \selection afterSelection ->
      pconstr (pat 0 afterSelection) $ \sourceTag _ ->
        plet (sourceTag #== 1) $ \sourceAbsent ->
          pif
            (sourceAbsent #|| pconstr (pat 0 afterAuthenticated) (\missing _ -> missing #== 1))
            (some sourceAbsent selection)
            none

{- | The position @observed_fault_v1@ builds: the selection's coordinate, with
@SourceRequired@ (0) when the source is absent and @RedeemerRequired@ (1)
otherwise.
-}
pobservedPosition :: Term s PBool -> Term s PData -> (PurposeFaultPosition s -> Term s r) -> Term s r
pobservedPosition sourceAbsent selection k =
  pnonEmpty (pconstrFields (pat 2 (pconstrFields selection))) $ \kind afterKind ->
    k (PurposeFaultPosition (PurposeCoordinate (pasInt # kind) (pasInt # pat 0 afterKind)) (pif sourceAbsent 0 1))

{- | For a leaf rejected for @ScriptSourceMissing@ (31) or @RedeemerMissing@
(32), by the fact: @holds@ when the fact is the leaf's predicate
(@SourceAbsent@, @RedeemerAbsent@), @refuted@ when it is a fact
@claimed_source_missing_is_false_v1@ or @claimed_redeemer_missing_is_false_v1@
takes as false (@ImpossiblePurpose@ or @SourcePresent@; @ImpossiblePurpose@,
@SourceAbsent@, @NativeSource@ or @RedeemerPresent@). Any other fact fails, and
any other reason is @other@.
-}
ppredicate :: Term s PInteger -> Fact s -> Term s r -> Term s r -> Term s r -> Term s r
ppredicate reasonTag fact holds refuted other =
  pif
    (reasonTag #== 31)
    (pif (fact.tag #== 2) holds (pguard (fact.tag #== 1 #|| fact.tag #== 4) refuted))
    ( pif
        (reasonTag #== 32)
        (pif (fact.tag #== 6) holds (pguard (0 #< fact.tag #&& fact.tag #< 6 #&& fact.tag #/= 4) refuted))
        other
    )

{- | @leaf_admits_observed_v1@ of a reason's constructor index and fields: a
reason outside the purpose phase (8) needs @NotRequired@ and is admitted when
earlier. In it, the leaf's own predicate, when the fact confirms it, is placed
at the reason's coordinate and compared with the observed position; a refuted
predicate is not admitted. The unused audits come after every purpose and are
not admitted; any other reason of the phase is, with @NotRequired@.
-}
pleafAdmitsObserved :: Term s PInteger -> Term s (PBuiltinList PData) -> PurposeFaultPosition s -> Fact s -> Term s PBool
pleafAdmitsObserved reasonTag fields observed fact =
  plet (pphaseOf # reasonTag # fields # pconstant False) $ \phase ->
    pif (phase #/= 8) (pguard (notRequired fact) (phase #< 8)) $
      -- The predicate's sub-check: `SourceRequired` (0) for 31,
      -- `RedeemerRequired` (1) for 32.
      let atReason =
            pnonEmpty fields $ \kind afterKind ->
              ppurposePositionPrecedesOrEquals
                (PurposeFaultPosition (PurposeCoordinate (pasInt # kind) (pasInt # pat 0 afterKind)) (reasonTag - 31))
                observed
       in ppredicate
            reasonTag
            fact
            atReason
            (pconstant False)
            (pguard (notRequired fact) (pinvert (reasonTag #== 33 #|| reasonTag #== 34)))

{- | @redeemer_pointer_convicts_v1@ with @redeemer_unused_v1@ as a code: 1 for
@Some(True)@ (@ImpossiblePurpose@, @NativeSource@, @RedeemerRepeated@), 2 for
@Some(False)@ (@SourcePresent@), 0 for @None@ (@SourceAbsent@,
@RedeemerOutOfRange@); any other fact fails. A leaf rejected for
@UnusedRedeemer@ at this index is refuted when a purpose consumes the
redeemer or the field has none at the index; any other leaf convicts on an
unused redeemer whose audit it does not admit.
-}
predeemerPointerConvicts :: forall s. Term s PData -> Fact s -> Term s PInteger -> Term s PBool
predeemerPointerConvicts subject fact redeemerIndexTerm =
  plet (pcaseInt fact.tag [perror, 1, 0, 1, 2, perror, perror, 1, 0 :: Term s PInteger]) $ \unused ->
    plet redeemerIndexTerm $ \redeemerIndex ->
      pif
        ( pconstr (pat 5 (pconstrFields subject)) $ \option optionFields ->
            option #== 0
              #&& pconstr (pat 0 optionFields) (\reasonTag fields -> reasonTag #== 34 #&& pasInt # pnonEmpty fields const #== redeemerIndex)
        )
        (unused #== 2 #|| fact.tag #== 8 #&& fact.bare)
        (unused #== 1 #&& pinvert (pleafAdmitsLaterFault subject (pconstant False) (UnusedAuditFault (UnusedAuditPosition 1 redeemerIndex))))
