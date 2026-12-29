{- | Validation-trace @PhaseANativeScripts@ validators (P105 + P106): ports all
17 blueprint validators (34 handlers) under
@onchain/aiken/validators/fraud-proofs/validation-trace/@:

* Prepare & control (5 spend):
  * @phase_a_native_scripts_v1.main@ ('vtPhaseANativeScriptsV1')
  * @phase_a_native_scripts_advance_semantic_v1.main@ ('vtPhaseANativeScriptsAdvanceSemanticV1')
  * @phase_a_native_scripts_frame_semantic_v1.main@ ('vtPhaseANativeScriptsFrameSemanticV1')
  * @phase_a_native_scripts_item_semantic_v1.main@ ('vtPhaseANativeScriptsItemSemanticV1')
  * @phase_a_native_scripts_token_head_semantic_v1.main@ ('vtPhaseANativeScriptsTokenHeadSemanticV1')
* Token payload resolvers (10 spend):
  * @phase_a_native_scripts_all_or_any_container_frame_payload_semantic_v1.main@
  * @phase_a_native_scripts_all_or_any_empty_container_payload_semantic_v1.main@
  * @phase_a_native_scripts_at_least_container_frame_payload_semantic_v1.main@
  * @phase_a_native_scripts_at_least_empty_container_payload_semantic_v1.main@
  * @phase_a_native_scripts_timelock_payload_semantic_v1.main@
  * @phase_a_native_scripts_signature_empty_payload_semantic_v1.main@
  * @phase_a_native_scripts_signature_above_last_payload_semantic_v1.main@
  * @phase_a_native_scripts_signature_below_first_payload_semantic_v1.main@
  * @phase_a_native_scripts_signature_between_payload_semantic_v1.main@
  * @phase_a_native_scripts_signature_membership_payload_semantic_v1.main@
* Item withdraw yields (2 withdraw):
  * @phase_a_native_scripts_item_yields_v1.native@ ('vtPhaseANativeScriptsItemYieldsNativeV1')
  * @phase_a_native_scripts_item_yields_v1.foreign@ ('vtPhaseANativeScriptsItemYieldsForeignV1')

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/validation-trace-dispute/@ never decodes spend
redeemers for @phase_a_native_scripts_*@. All 15 spend validators enforce D2
same-name sibling-thread uniqueness via 'pcontinueValidationTrace' /
'pthreadInput'; the item dispatcher authenticates the native or foreign withdraw
yield via 'prequireSemanticYieldV1' (L3/L8/L17).
-}
module Midgard.FaultProof.ValidationTrace.PhaseANativeValidators (
  -- * Prepare & control (5 spend)
  vtPhaseANativeScriptsV1,
  vtPhaseANativeScriptsAdvanceSemanticV1,
  vtPhaseANativeScriptsFrameSemanticV1,
  vtPhaseANativeScriptsItemSemanticV1,
  vtPhaseANativeScriptsTokenHeadSemanticV1,

  -- * Container & timelock payload resolvers (5 spend)
  vtPhaseANativeScriptsAllOrAnyContainerFramePayloadSemanticV1,
  vtPhaseANativeScriptsAllOrAnyEmptyContainerPayloadSemanticV1,
  vtPhaseANativeScriptsAtLeastContainerFramePayloadSemanticV1,
  vtPhaseANativeScriptsAtLeastEmptyContainerPayloadSemanticV1,
  vtPhaseANativeScriptsTimelockPayloadSemanticV1,

  -- * Signature payload resolvers (5 spend)
  vtPhaseANativeScriptsSignatureEmptyPayloadSemanticV1,
  vtPhaseANativeScriptsSignatureAboveLastPayloadSemanticV1,
  vtPhaseANativeScriptsSignatureBelowFirstPayloadSemanticV1,
  vtPhaseANativeScriptsSignatureBetweenPayloadSemanticV1,
  vtPhaseANativeScriptsSignatureMembershipPayloadSemanticV1,

  -- * Item withdraw yields (2 withdraw)
  vtPhaseANativeScriptsItemYieldsNativeV1,
  vtPhaseANativeScriptsItemYieldsForeignV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.PhaseANativeScripts (
  auxNativeScriptFrameWitness,
  auxNativeScriptTokenWitness,
  auxTransactionFieldChunkWitness,
  pverifyPhaseANativeAdvanceSemanticsV1,
  pverifyPhaseANativeAllOrAnyContainerFramePayloadSemanticsV1,
  pverifyPhaseANativeAllOrAnyEmptyContainerPayloadSemanticsV1,
  pverifyPhaseANativeAtLeastContainerFramePayloadSemanticsV1,
  pverifyPhaseANativeAtLeastEmptyContainerPayloadSemanticsV1,
  pverifyPhaseANativeFrameSemanticsV1,
  pverifyPhaseANativeItemDispatchV1,
  pverifyPhaseANativeItemForeignPayloadV1,
  pverifyPhaseANativeItemNativePayloadV1,
  pverifyPhaseANativeSignatureAboveLastPayloadSemanticsV1,
  pverifyPhaseANativeSignatureBelowFirstPayloadSemanticsV1,
  pverifyPhaseANativeSignatureBetweenPayloadSemanticsV1,
  pverifyPhaseANativeSignatureEmptyPayloadSemanticsV1,
  pverifyPhaseANativeSignatureMembershipOrNoProofV1,
  pverifyPhaseANativeTimelockPayloadSemanticsV1,
  pverifyPhaseANativeTokenHeadSemanticsV1,
 )
import Midgard.FaultProof.ValidationTrace.Core (phasePhaseANativeScripts)
import Midgard.FaultProof.ValidationTrace.Resolution (
  pcontinueAction,
  pisWinningResolution,
  prepareSelectedValidator,
  semanticWinningActionValidator,
  semanticWinningActionValidator3,
 )
import Midgard.FaultProof.ValidationTrace.Yields (
  phaseAForeignRole,
  phaseANativeRole,
  prequireSemanticYieldV1,
  puniquePhaseADispatch,
 )
import Midgard.Lib.Context (
  pindexFrom0,
  pinlineDatum,
  poutput,
  pscriptContext,
  purposeRewarding,
  txInputs,
  txOutputs,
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
  pnonEmpty,
  (#&&),
  (#||),
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (..))

-- Shared builders -------------------------------------------------------------

tokenNoSigValidator ::
  Env ->
  (forall s. Term s (PData :--> PData :--> PData :--> PData :--> PBool)) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
tokenNoSigValidator env verifyFn =
  semanticWinningActionValidator env phasePhaseANativeScripts $ \action _ k ->
    pfieldsN 5 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, chunkProofD, nextChunkOptD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxNativeScriptTokenWitness [chunkProofD, nextChunkOptD, pconstant (Constr 0 [])])
          (\pre -> verifyFn # pre # transition # chunkProofD # nextChunkOptD)
      _ -> \_ -> error "pfieldsN 5 binds five fields"

tokenWithSigValidator ::
  Env ->
  ( forall s.
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PBool
  ) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
tokenWithSigValidator env verifyWithSig =
  semanticWinningActionValidator env phasePhaseANativeScripts $ \action _ k ->
    pfieldsN 6 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, chunkProofD, nextChunkOptD, sigPrfD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxNativeScriptTokenWitness [chunkProofD, nextChunkOptD, sigPrfD])
          (\pre -> verifyWithSig pre transition chunkProofD nextChunkOptD sigPrfD)
      _ -> \_ -> error "pfieldsN 6 binds six fields"

itemYieldValidator ::
  ( forall s.
    Term s PData ->
    Term s PData ->
    MachineFieldDoor s ->
    Term s PByteString ->
    Term s PData ->
    Term s PData ->
    Term s PBool
  ) ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
itemYieldValidator verifyPayload = plam $ \dispHashD awardHashD preimageCertPolD grammarCertPolD ctx ->
  pscriptContext ctx $ \tx route purpose _ ->
    pguard (purpose #== pconstant purposeRewarding) $
      pcheck $
        pats [txInputs, txReferenceInputs, txOutputs, txRedeemers] tx $ \case
          [inputsD, refsD, outputsD, redeemersD] ->
            puniquePhaseADispatch (pasByteStr # dispHashD) (pasList # inputsD) (pasMap # redeemersD) $ \stepDatumD spendRedD _ ->
              pcontinueAction spendRedD $ \aFs ->
                pats [1, 2, 5] aFs $ \case
                  [outIdxD, transition, carriage] ->
                    pconstr (pat 1 (pconstrFields stepDatumD)) $ \sTag sFs ->
                      pguard (sTag #== 0) $
                        pnonEmpty sFs $ \preparedStateD moreS ->
                          pnoMore moreS $
                            poutput (pindexFrom0 (pasInt # outIdxD) (pasList # outputsD)) $ \outAddr _ outDat _ ->
                              pconstr (pat 0 (pconstrFields outAddr)) $ \cTag cFs ->
                                pguard (cTag #== 1 #&& pasByteStr # pat 0 cFs #== pasByteStr # awardHashD)
                                  $ pguard
                                    ( pconstr (pat 1 (pconstrFields (pinlineDatum outDat))) $ \tag fields ->
                                        tag #== 0 #&& pnonEmpty fields (\state more -> pnoMore more (pisWinningResolution state))
                                    )
                                  $ let preState = pat 1 (pconstrFields (pat 1 (pconstrFields preparedStateD)))
                                        door =
                                          MachineFieldDoor
                                            { mfdReferenceInputs = pasList # refsD
                                            , mfdCertificatePolicyId = pasByteStr # preimageCertPolD
                                            }
                                     in verifyPayload preState transition door (pasByteStr # grammarCertPolD) route carriage
                  _ -> perror
          _ -> perror

-- Prepare & control (5 spend) -------------------------------------------------

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_v1.main@.
vtPhaseANativeScriptsV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsV1 env = prepareSelectedValidator env phasePhaseANativeScripts

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_advance_semantic_v1.main@.
vtPhaseANativeScriptsAdvanceSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsAdvanceSemanticV1 env =
  semanticWinningActionValidator env phasePhaseANativeScripts $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (Constr 0 []))
          (\pre -> pverifyPhaseANativeAdvanceSemanticsV1 # pre # transition)
      _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_frame_semantic_v1.main@.
vtPhaseANativeScriptsFrameSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsFrameSemanticV1 env =
  semanticWinningActionValidator env phasePhaseANativeScripts $ \action _ k ->
    pfieldsN 4 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, frameD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxNativeScriptFrameWitness [frameD])
          (\pre -> pverifyPhaseANativeFrameSemanticsV1 # pre # transition # frameD)
      _ -> \_ -> error "pfieldsN 4 binds four fields"

{- | @fraud_proofs/validation_trace/phase_a_native_scripts_item_semantic_v1.main@.

Parameters in blueprint order: @award_script_hash@,
@computation_thread_policy_id@, @reference_script_auth_policy_id@.
-}
vtPhaseANativeScriptsItemSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsItemSemanticV1 env =
  semanticWinningActionValidator3 env phasePhaseANativeScripts $ \authPolicy action tx k ->
    pfieldsN 8 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, fiD, iiD, carriage, yieldIdxD, yieldKindD] -> \_ ->
        plet (pasInt # yieldKindD) $ \yieldKind ->
          pguard (yieldKind #== 0 #|| yieldKind #== 1) $
            plet (pif (yieldKind #== 0) (pconstant phaseANativeRole) (pconstant phaseAForeignRole)) $ \role ->
              pevaluated (prequireSemanticYieldV1 tx authPolicy role (pasInt # yieldIdxD)) $
                k
                  (pasInt # inIdxD)
                  (pasInt # outIdxD)
                  transition
                  (pconstrOf auxTransactionFieldChunkWitness [fiD, iiD, carriage])
                  (\pre -> pverifyPhaseANativeItemDispatchV1 pre transition (pasInt # fiD) (pasInt # iiD))
      _ -> \_ -> error "pfieldsN 8 binds eight fields"

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_token_head_semantic_v1.main@.
vtPhaseANativeScriptsTokenHeadSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsTokenHeadSemanticV1 env = tokenNoSigValidator env pverifyPhaseANativeTokenHeadSemanticsV1

-- Container & timelock payload resolvers (5 spend) ----------------------------

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_all_or_any_container_frame_payload_semantic_v1.main@.
vtPhaseANativeScriptsAllOrAnyContainerFramePayloadSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsAllOrAnyContainerFramePayloadSemanticV1 env =
  tokenNoSigValidator env pverifyPhaseANativeAllOrAnyContainerFramePayloadSemanticsV1

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_all_or_any_empty_container_payload_semantic_v1.main@.
vtPhaseANativeScriptsAllOrAnyEmptyContainerPayloadSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsAllOrAnyEmptyContainerPayloadSemanticV1 env =
  tokenNoSigValidator env pverifyPhaseANativeAllOrAnyEmptyContainerPayloadSemanticsV1

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_at_least_container_frame_payload_semantic_v1.main@.
vtPhaseANativeScriptsAtLeastContainerFramePayloadSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsAtLeastContainerFramePayloadSemanticV1 env =
  tokenNoSigValidator env pverifyPhaseANativeAtLeastContainerFramePayloadSemanticsV1

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_at_least_empty_container_payload_semantic_v1.main@.
vtPhaseANativeScriptsAtLeastEmptyContainerPayloadSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsAtLeastEmptyContainerPayloadSemanticV1 env =
  tokenNoSigValidator env pverifyPhaseANativeAtLeastEmptyContainerPayloadSemanticsV1

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_timelock_payload_semantic_v1.main@.
vtPhaseANativeScriptsTimelockPayloadSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsTimelockPayloadSemanticV1 env =
  tokenNoSigValidator env pverifyPhaseANativeTimelockPayloadSemanticsV1

-- Signature payload resolvers (5 spend) ---------------------------------------

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_signature_empty_payload_semantic_v1.main@.
vtPhaseANativeScriptsSignatureEmptyPayloadSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsSignatureEmptyPayloadSemanticV1 env =
  tokenWithSigValidator env $ \pre transition chunkProofD nextChunkOptD sigPrfD ->
    pconstr sigPrfD $ \sTag sFs ->
      pguard (sTag #== 2) $
        pnonEmpty sFs $ \peaksD more ->
          pnoMore more $
            pverifyPhaseANativeSignatureEmptyPayloadSemanticsV1 pre transition chunkProofD nextChunkOptD (pasList # peaksD)

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_signature_above_last_payload_semantic_v1.main@.
vtPhaseANativeScriptsSignatureAboveLastPayloadSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsSignatureAboveLastPayloadSemanticV1 env =
  tokenWithSigValidator env $ \pre transition chunkProofD nextChunkOptD sigPrfD ->
    pconstr sigPrfD $ \sTag sFs ->
      pguard (sTag #== 4) $
        pfieldsN 3 sFs $ \case
          [peaksD, lastHashD, sibsD] -> \_ ->
            pverifyPhaseANativeSignatureAboveLastPayloadSemanticsV1
              pre
              transition
              chunkProofD
              nextChunkOptD
              (pasList # peaksD)
              (pasByteStr # lastHashD)
              (pasList # sibsD)
          _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_signature_below_first_payload_semantic_v1.main@.
vtPhaseANativeScriptsSignatureBelowFirstPayloadSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsSignatureBelowFirstPayloadSemanticV1 env =
  tokenWithSigValidator env $ \pre transition chunkProofD nextChunkOptD sigPrfD ->
    pconstr sigPrfD $ \sTag sFs ->
      pguard (sTag #== 3) $
        pfieldsN 3 sFs $ \case
          [peaksD, firstHashD, sibsD] -> \_ ->
            pverifyPhaseANativeSignatureBelowFirstPayloadSemanticsV1
              pre
              transition
              chunkProofD
              nextChunkOptD
              (pasList # peaksD)
              (pasByteStr # firstHashD)
              (pasList # sibsD)
          _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_signature_between_payload_semantic_v1.main@.
vtPhaseANativeScriptsSignatureBetweenPayloadSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsSignatureBetweenPayloadSemanticV1 env =
  tokenWithSigValidator env $ \pre transition chunkProofD nextChunkOptD sigPrfD ->
    pconstr sigPrfD $ \sTag sFs ->
      pguard (sTag #== 5) $
        pfieldsN 6 sFs $ \case
          [peaksD, lowerIdxD, lowerHashD, lowerSibsD, upperHashD, upperSibsD] -> \_ ->
            pverifyPhaseANativeSignatureBetweenPayloadSemanticsV1
              pre
              transition
              chunkProofD
              nextChunkOptD
              (pasList # peaksD)
              (pasInt # lowerIdxD)
              (pasByteStr # lowerHashD)
              (pasList # lowerSibsD)
              (pasByteStr # upperHashD)
              (pasList # upperSibsD)
          _ -> \_ -> error "pfieldsN 6 binds six fields"

-- | @fraud_proofs/validation_trace/phase_a_native_scripts_signature_membership_payload_semantic_v1.main@.
vtPhaseANativeScriptsSignatureMembershipPayloadSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsSignatureMembershipPayloadSemanticV1 env =
  tokenWithSigValidator env $ \pre transition chunkProofD nextChunkOptD sigPrfD ->
    pverifyPhaseANativeSignatureMembershipOrNoProofV1 # pre # transition # chunkProofD # nextChunkOptD # sigPrfD

-- Item withdraw yields (2 withdraw) -------------------------------------------

{- | @fraud_proofs/validation_trace/phase_a_native_scripts_item_yields_v1.native@.

Parameters in blueprint order: @dispatcher_script_hash@, @award_script_hash@,
@field_preimage_certificate_policy_id@, @field_grammar_certificate_policy_id@.
-}
vtPhaseANativeScriptsItemYieldsNativeV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsItemYieldsNativeV1 = itemYieldValidator pverifyPhaseANativeItemNativePayloadV1

{- | @fraud_proofs/validation_trace/phase_a_native_scripts_item_yields_v1.foreign@.

Parameters in blueprint order: @dispatcher_script_hash@, @award_script_hash@,
@field_preimage_certificate_policy_id@, @field_grammar_certificate_policy_id@.
-}
vtPhaseANativeScriptsItemYieldsForeignV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtPhaseANativeScriptsItemYieldsForeignV1 = itemYieldValidator pverifyPhaseANativeItemForeignPayloadV1
