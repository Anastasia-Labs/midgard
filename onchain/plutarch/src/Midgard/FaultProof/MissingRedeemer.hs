{-# LANGUAGE DuplicateRecordFields #-}

{- | Missing-redeemer fault-proof family (P038): ports
@onchain/aiken/lib/midgard/fraud-proofs/missing-redeemer/{entry,step-02,step-03,step-04}.ak@
and all four validators under
@onchain/aiken/validators/fraud-proofs/missing-redeemer/@:

* @family_entry.main@: hands @BoundIndexV1@ unchanged to purpose selection
  (@Observe@), or starts a claimed-only @ClaimContextV1@ for a leaf whose
  rejection reason is @RedeemerMissing@ (tag 32, @Claim@).
* @step_02.main@: verifies @SourceSelectionV1@ carries a matching present
  purpose and redeemer-bearing source (PlutusV3 tag 3 or MidgardV1 tag 128),
  and opens field 8 for grammar certification.
* @step_03.main@: certifies up to 16 field-8 envelopes per batch, looping to
  itself while certifying and handing off to @step_04@ once complete.
* @step_04.main@: advances the bounded field-8 pointer scan (@Scan@) or emits
  the observed @ClaimContextV1@ to @claim_start@ (@Finish@).

Off-chain decoder audit: @demo/midgard-fault-proofs/src/missing-redeemer/routes.ts@
and @direct-purpose-family/pointer-scan.ts@ encode spend redeemers and decode
only step datums (@DirectPurposeSelectDatum@, @MissingRedeemerStartDatum@,
@MissingRedeemerScanDatum@, @DirectClaimStartDatum@). All written output datums
match the canonical wire layout byte for byte, and spend redeemers are read by
position (D1).
-}
module Midgard.FaultProof.MissingRedeemer (
  -- * Constants
  redeemerMissingReasonTag,

  -- * Rule helpers
  pmissingRedeemerClaimContextV1,

  -- * Validators
  missingRedeemerFamilyEntry,
  missingRedeemerStep02,
  missingRedeemerStep03,
  missingRedeemerStep04,
) where

import Midgard.FaultProof.DirectScriptDerivation.Claim (pclaimedContext, pobservedContext)
import Midgard.FaultProof.DirectScriptDerivation.RedeemerScan (
  predeemerScanAdvanceV1,
  predeemerScanCertifyV1,
  predeemerScanDecisionV1,
  predeemerScanInitialV1,
 )
import Midgard.FaultProof.Step (Move (..), classicStep, indexedStep)
import Midgard.FaultProof.Thread (Thread (..))
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  (#&&),
  pat,
  pcaseInt,
  pconstr,
  pconstrFields,
  pfieldsN,
  pguard,
 )
import Plutarch.Prelude hiding ((#&&), (#||))

-- Constants -------------------------------------------------------------------

-- | Constructor index of @RejectionReasonV1.RedeemerMissing@ (phase 8).
redeemerMissingReasonTag :: Integer
redeemerMissingReasonTag = 32

-- Rule helpers ----------------------------------------------------------------

-- | @missing_redeemer/entry.claim_context_v1(bound)@.
pmissingRedeemerClaimContextV1 :: Term s PData -> Term s PData
pmissingRedeemerClaimContextV1 boundIndexD =
  let subject = pat 0 (pconstrFields (pat 0 (pconstrFields boundIndexD)))
   in pconstr (pat 5 (pconstrFields subject)) $ \optTag optFields ->
        pguard (optTag #== 0) $
          pconstr (pat 0 optFields) $ \rTag _ ->
            pguard (rTag #== pconstant redeemerMissingReasonTag) $
              pclaimedContext boundIndexD

-- Validators ------------------------------------------------------------------

{- | @fraud_proofs/missing_redeemer/family_entry.main@.

Parameters in blueprint order: @purpose_select_hash@, @claim_start_hash@,
@thread_policy@, @ctx@.
-}
missingRedeemerFamilyEntry ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
missingRedeemerFamilyEntry = plam $ \purposeSelectHashD claimStartHashD threadPolicy ctx ->
  indexedStep
    threadPolicy
    []
    ( \arm _ boundIndex move ->
        pcaseInt
          arm
          [ -- 0: Observe
            move.nextHash #== pasByteStr # purposeSelectHashD #&& move.nextState #== boundIndex
          , -- 1: Claim
            move.nextHash #== pasByteStr # claimStartHashD #&& move.nextState #== pmissingRedeemerClaimContextV1 boundIndex
          ]
    )
    ctx

{- | @fraud_proofs/missing_redeemer/step_02.main@.

Parameters in blueprint order: @next_step_hash@, @computation_thread_policy@,
@field_preimage_certificate_policy@, @ctx@.
-}
missingRedeemerStep02 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
missingRedeemerStep02 = plam $ \nextStepHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest authenticated move ->
        move.nextHash #== pasByteStr # nextStepHashD
          #&& move.nextState
            #== predeemerScanInitialV1
              authenticated
              (pat 0 rest)
              (pasList # move.field txReferenceInputs)
              (pasByteStr # certPolicyD)
    )
    ctx

{- | @fraud_proofs/missing_redeemer/step_03.main@.

Parameters in blueprint order: @next_step_hash@, @computation_thread_policy@,
@field_preimage_certificate_policy@, @ctx@.
-}
missingRedeemerStep03 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
missingRedeemerStep03 = plam $ \nextStepHashD threadPolicy certPolicyD ctx ->
  indexedStep
    threadPolicy
    [txReferenceInputs]
    ( \_ rest scanState move ->
        pfieldsN 3 rest $ \case
          [openingD, cpBytesD, budgetD] -> \_ ->
            predeemerScanCertifyV1
              scanState
              openingD
              (pasByteStr # cpBytesD)
              (pasInt # budgetD)
              (pasList # move.field txReferenceInputs)
              (pasByteStr # certPolicyD)
              $ \expected isWalking ->
                move.nextHash #== pif isWalking (pasByteStr # nextStepHashD) move.thread.ownHash
                  #&& move.nextState #== expected
          _ -> \_ -> perror
    )
    ctx

{- | @fraud_proofs/missing_redeemer/step_04.main@.

Parameters in blueprint order: @claim_start_hash@, @computation_thread_policy@,
@field_preimage_certificate_policy@, @ctx@.
-}
missingRedeemerStep04 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
missingRedeemerStep04 = plam $ \claimStartHashD threadPolicy certPolicyD ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        pconstr action $ \arm armFields ->
          pcaseInt
            arm
            [ -- 0: Scan { args: ProgressArgsV1 }
              pfieldsN 5 (pconstrFields (pat 0 armFields)) $ \case
                [inIdxD, outIdxD, openingD, cpBytesD, budgetD] -> \_ ->
                  continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                    pconstr move.thread.state $ \opt optFields ->
                      pguard (opt #== 0) $
                        move.nextHash #== move.thread.ownHash
                          #&& move.nextState
                            #== predeemerScanAdvanceV1
                              (pat 0 optFields)
                              openingD
                              (pasByteStr # cpBytesD)
                              (pasInt # budgetD)
                              (pasList # move.field txReferenceInputs)
                              (pasByteStr # certPolicyD)
                _ -> \_ -> perror
            , -- 1: Finish { input_index, output_index }
              pfieldsN 2 armFields $ \case
                [inIdxD, outIdxD] -> \_ ->
                  continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                    pconstr move.thread.state $ \opt optFields ->
                      pguard (opt #== 0) $
                        predeemerScanDecisionV1 (pat 0 optFields) $ \authenticated redeemerMissing ->
                          move.nextHash #== pasByteStr # claimStartHashD
                            #&& move.nextState #== pobservedContext authenticated redeemerMissing
                _ -> \_ -> perror
            ]
    )
    ctx
