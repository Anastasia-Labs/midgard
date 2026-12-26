{-# LANGUAGE DuplicateRecordFields #-}

{- | Validation-trace CanonicalDecode phase validators (P087): ports all seven
validators under @onchain/aiken/validators/fraud-proofs/validation-trace/@:

* @canonical_decode_v1.main@ ('vtCanonicalDecodeV1'): prepares a
  @CanonicalDecode@ one-step transition, committing to
  @hash_one_step_evidence(transition, NoAuxiliaryWitness)@
* @canonical_decode_empty_semantic_v1.main@ ('vtCanonicalDecodeEmptySemanticV1'):
  verifies an empty-field @CanonicalDecode@ step directly to @award_v1@
* @canonical_decode_item_semantic_v1.main@ ('vtCanonicalDecodeItemSemanticV1'):
  authenticates the committed transition into @AuthenticatedCanonicalDecodeItemV1@
* @canonical_decode_item_source_v1.main@ ('vtCanonicalDecodeItemSourceV1'):
  binds the compact proof source and field commitment\/length into
  @PreparedCanonicalDecodeItemV1@
* @canonical_decode_item_observe_v1.main@ ('vtCanonicalDecodeItemObserveV1'):
  opens the field item via inline\/tier-2\/tier-3 carriage (@Observe@) or a
  @ValidationProofItemDatumV1@ reference input (@ObserveReference@) using a
  single compiled routed §8.8 field door
* @canonical_decode_item_proof_v1.main@ ('vtCanonicalDecodeItemProofV1'):
  verifies observation consistency and item encoded width into
  @VerifiedCanonicalDecodeItemV1@
* @canonical_decode_item_settlement_v1.main@ ('vtCanonicalDecodeItemSettlementV1'):
  permissionlessly (@Anyone@) settles the verified item step to @award_v1@

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/validation-trace-dispute/one-step-canonical-decode.ts@
builds transactions and reads datums\/auxiliary evidence only, never decoding
spend redeemers. All seven validators route through 'pcontinueValidationTrace'
and enforce D2 same-name sibling-thread uniqueness via 'pthreadInput'.
-}
module Midgard.FaultProof.ValidationTrace.CanonicalDecodeValidators (
  vtCanonicalDecodeV1,
  vtCanonicalDecodeEmptySemanticV1,
  vtCanonicalDecodeItemSemanticV1,
  vtCanonicalDecodeItemSourceV1,
  vtCanonicalDecodeItemObserveV1,
  vtCanonicalDecodeItemProofV1,
  vtCanonicalDecodeItemSettlementV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.Thread (Mover (..))
import Midgard.FaultProof.ValidationMachine.CanonicalDecode (
  pbindCanonicalDecodeItemSourceV1,
  pobserveCanonicalDecodeItemRoutedV1,
  pverifyCanonicalDecodeEmptySemanticsV1,
  pverifyCanonicalDecodeItemObservationV1,
  pverifyCanonicalDecodeItemSuccessorV1,
 )
import Midgard.FaultProof.ValidationMachine.CanonicalDecodeStaging qualified as Staging
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationTrace.Core (pconstrTag, phaseCanonicalDecode)
import Midgard.FaultProof.ValidationTrace.Resolution (
  pcontinueValidationTraceUnpacked,
  phashOneStepEvidence,
  pprepareSemanticResolution,
  pwinningResolution,
  pwithVtSpendUnpacked,
  semanticWinningActionValidator,
 )
import Midgard.Lib.Context (
  pindexFrom0,
  pinlineDatum,
  pinput,
  pnoReferenceScript,
  poutput,
  txReferenceInputs,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pnoMore,
  (#&&),
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Shared spend-only validation-trace step wrapper -----------------------------

-- | Spend-only validation-trace step wrapper with @rTag == 0@ expiry release
-- and @rTag == 1@ @Continue(action)@ via 'pwithVtSpendUnpacked' +
-- 'pcontinueValidationTraceUnpacked'.
vtContinueStep ::
  Env ->
  Mover ->
  Term s PByteString ->
  Term s PData ->
  ( Term s (PBuiltinList PData) ->
    Term s PInteger ->
    Term s (PBuiltinList PData) ->
    ( Term s PInteger ->
      Term s PInteger ->
      (Term s PData -> Term s PByteString -> Term s PData -> Term s PBool) ->
      Term s PBool
    ) ->
    Term s PBool
  ) ->
  Term s PUnit
vtContinueStep env mover threadPolicy ctx k =
  plet threadPolicy $ \tp ->
    pwithVtSpendUnpacked tp ctx $ \tx ownRef proverD expiryHeaderD inState action ->
      pconstr action $ \aTag aFs ->
        k tx aTag aFs $ \inIdx outIdx onState ->
          pcontinueValidationTraceUnpacked env mover tp proverD expiryHeaderD inIdx outIdx ownRef tx $ \_ _ _ outHash outState ->
            onState inState outHash outState

-- | Shared 2-index @Continue(Action { input_index, output_index })@ validator.
vtTwoIndexStep ::
  Env ->
  Mover ->
  ( forall s.
    Term s PByteString ->
    Term s PData ->
    Term s PByteString ->
    Term s PData ->
    Term s PBool
  ) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
vtTwoIndexStep env mover step = plam $ \targetHashD threadPolicyD ctx ->
  vtContinueStep env mover (pasByteStr # threadPolicyD) ctx $ \_ _ aFs cont ->
    pfieldsN 2 aFs $ \case
      [inIdxD, outIdxD] -> \_ ->
        cont (pasInt # inIdxD) (pasInt # outIdxD) $ \state outHash outState ->
          step (pasByteStr # targetHashD) state outHash outState
      _ -> \_ -> error "pfieldsN 2 binds two fields"

-- 1. canonical_decode_v1.main -------------------------------------------------

{- | @fraud_proofs/validation_trace/canonical_decode_v1.main@.

Parameters in blueprint order: @semantic_resolver_script_hashes@,
@computation_thread_policy_id@.
-}
vtCanonicalDecodeV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCanonicalDecodeV1 env = plam $ \resolverHashesD threadPolicyD ctx ->
  vtContinueStep env ProverOnly (pasByteStr # threadPolicyD) ctx $ \_ _ aFs cont ->
    pfieldsN 4 aFs $ \case
      [inIdxD, outIdxD, resolverIdxD, transition] -> \_ ->
        plet (pasByteStr # pindexFrom0 (pasInt # resolverIdxD) (pasList # resolverHashesD)) $ \selectedResolverHash ->
          cont (pasInt # inIdxD) (pasInt # outIdxD) $ \state outHash outState ->
            pconstrTag (pat 7 (pconstrFields (pat 1 (pconstrFields state)))) #== pconstant phaseCanonicalDecode
              #&& outHash #== selectedResolverHash
              #&& outState #== pprepareSemanticResolution # state # transition # pconstant (Constr 0 [])
      _ -> \_ -> error "pfieldsN 4 binds four fields"

-- 2. canonical_decode_empty_semantic_v1.main ----------------------------------

{- | @fraud_proofs/validation_trace/canonical_decode_empty_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@.
-}
vtCanonicalDecodeEmptySemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCanonicalDecodeEmptySemanticV1 env =
  semanticWinningActionValidator env phaseCanonicalDecode $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (Constr 0 []))
          (\pre -> pverifyCanonicalDecodeEmptySemanticsV1 # pre # transition)
      _ -> \_ -> error "pfieldsN 3 binds three fields"

-- 3. canonical_decode_item_semantic_v1.main -----------------------------------

{- | @fraud_proofs/validation_trace/canonical_decode_item_semantic_v1.main@.

Parameters in blueprint order: @source_binder_script_hash@,
@computation_thread_policy_id@.
-}
vtCanonicalDecodeItemSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCanonicalDecodeItemSemanticV1 env = plam $ \sourceBinderHashD threadPolicyD ctx ->
  vtContinueStep env ProverOnly (pasByteStr # threadPolicyD) ctx $ \_ _ aFs cont ->
    pfieldsN 3 aFs $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        cont (pasInt # inIdxD) (pasInt # outIdxD) $ \base outHash outState ->
          phashOneStepEvidence transition (pconstant (Constr 0 [])) #== pasByteStr # pat 2 (pconstrFields base)
            #&& outHash #== pasByteStr # sourceBinderHashD
            #&& outState #== Staging.pauthenticate # base # transition
      _ -> \_ -> error "pfieldsN 3 binds three fields"

-- 4. canonical_decode_item_source_v1.main -------------------------------------

{- | @fraud_proofs/validation_trace/canonical_decode_item_source_v1.main@.

Parameters in blueprint order: @observer_script_hash@,
@computation_thread_policy_id@.
-}
vtCanonicalDecodeItemSourceV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCanonicalDecodeItemSourceV1 env = vtTwoIndexStep env ProverOnly $ \observerHash authenticated outHash outState ->
  pats [1, 2] (pconstrFields authenticated) $ \case
    [base, transition] ->
      let preState = pat 1 (pconstrFields (pat 1 (pconstrFields base)))
       in Staging.pauthenticatedIsWellFormed # authenticated
            #&& outHash #== observerHash
            #&& outState #== Staging.pprepare # authenticated # (pbindCanonicalDecodeItemSourceV1 # preState # transition)
    _ -> perror

-- 5. canonical_decode_item_observe_v1.main ------------------------------------

{- | @fraud_proofs/validation_trace/canonical_decode_item_observe_v1.main@.

Parameters in blueprint order: @proof_verifier_script_hash@,
@computation_thread_policy_id@, @proof_item_script_hash@,
@field_preimage_certificate_policy_id@, @field_grammar_certificate_policy_id@.

Both @Observe@ (arm 0) and @ObserveReference@ (arm 1) share one compiled
continuation and one routed §8.8 field door; @ObserveReference@ verifies the
referenced @ValidationProofItemDatumV1@ (exact 4-field @Constr 0@, @version ==
1@, matching @transaction_id@ and @transaction_commitment@, no reference
script, script payment credential @proof_item_script_hash@) and wraps its
@field_preimage@ in @Inline@.
-}
vtCanonicalDecodeItemObserveV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtCanonicalDecodeItemObserveV1 env = plam $ \proofVerifierHashD threadPolicyD proofItemHashD preimageCertPolicyD grammarCertPolicyD ctx ->
  vtContinueStep env ProverOnly (pasByteStr # threadPolicyD) ctx $ \tx aTag aFs cont ->
    pfieldsN 4 aFs $ \case
        [inIdxD, outIdxD, thirdD, routeD] -> \_ ->
          cont (pasInt # inIdxD) (pasInt # outIdxD) $ \prepared outHash outState ->
            plet (pasList # pat txReferenceInputs tx) $ \refs ->
              plet (pat 1 (pconstrFields prepared)) $ \authenticated ->
                pats [1, 2] (pconstrFields authenticated) $ \case
                  [base, transition] ->
                    plet (pat 1 (pconstrFields (pat 1 (pconstrFields base)))) $ \preState ->
                      plet
                        ( pcaseInt
                            aTag
                            [ -- 0: Observe { input_index, output_index, carriage, route }
                              thirdD
                            , -- 1: ObserveReference { input_index, output_index, reference_input_index, route }
                              pinput (pindexFrom0 (pasInt # thirdD) refs) $ \_ refOut ->
                                poutput refOut $ \addr _ dat refScript ->
                                  pconstr (pat 0 (pconstrFields addr)) $ \cTag cFs ->
                                    pguard
                                      ( cTag #== 1
                                          #&& pasByteStr # pat 0 cFs #== pasByteStr # proofItemHashD
                                          #&& pnoReferenceScript refScript
                                      )
                                      $ pconstr (pinlineDatum dat)
                                      $ \iTag iFs ->
                                        pguard (iTag #== 0) $
                                          pfieldsN 4 iFs $ \case
                                            [verD, tidD, commD, preimgD] -> \moreI ->
                                              pnoMore moreI $
                                                pats [2, 3] (pconstrFields preState) $ \case
                                                  [preTxIdD, preTxCommD] ->
                                                    pguard
                                                      ( pasInt # verD #== 1
                                                          #&& pasByteStr # tidD #== pasByteStr # preTxIdD
                                                          #&& pasByteStr # commD #== pasByteStr # preTxCommD
                                                      )
                                                      (pconstrOf 0 [preimgD])
                                                  _ -> perror
                                            _ -> \_ -> error "pfieldsN 4 binds four fields"
                            ]
                        )
                        $ \carriage ->
                          Staging.ppreparedIsWellFormed # prepared
                            #&& outHash #== pasByteStr # proofVerifierHashD
                            #&& outState
                              #== Staging.pobserve
                                # prepared
                                # pobserveCanonicalDecodeItemRoutedV1
                                  (MachineFieldDoor refs (pasByteStr # preimageCertPolicyD))
                                  (pasByteStr # grammarCertPolicyD)
                                  routeD
                                  preState
                                  transition
                                  carriage
                  _ -> perror
        _ -> \_ -> error "pfieldsN 4 binds four fields"

-- 6. canonical_decode_item_proof_v1.main --------------------------------------

{- | @fraud_proofs/validation_trace/canonical_decode_item_proof_v1.main@.

Parameters in blueprint order: @successor_verifier_script_hash@,
@computation_thread_policy_id@.
-}
vtCanonicalDecodeItemProofV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCanonicalDecodeItemProofV1 env = vtTwoIndexStep env ProverOnly $ \succVerifierHash observed outHash outState ->
  pats [1, 2] (pconstrFields observed) $ \case
    [prepared, observation] ->
      pats [1, 2] (pconstrFields prepared) $ \case
        [authenticated, source] ->
          let transition = pat 2 (pconstrFields authenticated)
           in Staging.pobservedIsWellFormed # observed
                #&& outHash #== succVerifierHash
                #&& outState
                  #== Staging.pverify
                    # observed
                    # (pverifyCanonicalDecodeItemObservationV1 # transition # source # observation)
        _ -> perror
    _ -> perror

-- 7. canonical_decode_item_settlement_v1.main ---------------------------------

{- | @fraud_proofs/validation_trace/canonical_decode_item_settlement_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@. Permissionless (@Anyone@) settlement to
@award_v1@.
-}
vtCanonicalDecodeItemSettlementV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCanonicalDecodeItemSettlementV1 env = vtTwoIndexStep env Anyone $ \awardHash state outHash outState ->
  pats [1, 2] (pconstrFields state) $ \case
    [observed, proof] ->
      let prepared = pat 1 (pconstrFields observed)
       in pats [1, 2] (pconstrFields prepared) $ \case
            [authenticated, source] ->
              pats [1, 2] (pconstrFields authenticated) $ \case
                [base, transition] ->
                  let preState = pat 1 (pconstrFields (pat 1 (pconstrFields base)))
                   in Staging.pverifiedIsWellFormed # state
                        #&& pverifyCanonicalDecodeItemSuccessorV1 # preState # transition # source # proof
                        #&& outHash #== awardHash
                        #&& outState #== pwinningResolution
                _ -> perror
            _ -> perror
    _ -> perror
