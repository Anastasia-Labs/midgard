{-# LANGUAGE LambdaCase #-}

{- | Validation-trace ledger-output descriptor & non-datum proof stage withdraw
yield validators (12 real blueprint validators / 24 handlers @.withdraw@ +
@.else@, all @Env@-free, 1 parameter @dispatcher_script_hashes@):

* 4 Descriptor yields: @datum_summary@, @reference_script@, @scan_facts@,
  @value_summary@ (reusing "Midgard.Lib.LedgerOutput.Proof.Descriptor").
* 8 Proof stage yields: @structure@ (0), @value@ (1), @reference_script@ (8),
  @script_hash@ (9), @native_script@ (10), @structure_assets@ (11),
  @structure_optional@ (12), @structure_finish@ (13) (reusing
  "Midgard.Lib.LedgerOutput.Proof.Stages" and
  "Midgard.Lib.LedgerOutput.Proof.Descriptor").

Together with "Midgard.FaultProof.ValidationTrace.LedgerOutputProofDatumYields"
(18 validators), this completes 30/30 ledger-output proof/descriptor yields.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/@ never decodes
withdraw redeemers for any of these 12 yields (every handler ignores
@_redeemer: Data@ and reads claims from the unique dispatcher spend input).
-}
module Midgard.FaultProof.ValidationTrace.LedgerOutputProofRestYields (
  -- * 4 Descriptor yields
  vtLoDescDatumSummaryYield,
  vtLoDescReferenceScriptYield,
  vtLoDescScanFactsYield,
  vtLoDescValueSummaryYield,

  -- * 8 Proof stage yields
  vtLopStructureYield,
  vtLopValueYield,
  vtLopReferenceScriptYield,
  vtLopScriptHashYield,
  vtLopNativeScriptYield,
  vtLopStructureAssetsYield,
  vtLopStructureOptionalYield,
  vtLopStructureFinishYield,
) where

import Midgard.Lib.Context (
  pscriptContext,
  purposeRewarding,
  txInputs,
  txRedeemers,
 )
import Midgard.Lib.Data (pats, pcheck, pguard)
import Midgard.Lib.LedgerOutput.Proof.Descriptor (
  PClaim (..),
  PDescriptorClaim (..),
  pattest,
  pchunkWitness,
  pdatumSummaryIsPinned,
  pdispatchDescriptor,
  pdispatchDescriptorDeserialise,
  pdispatchStage,
  pnativeWitness,
  preferenceScriptIsPinned,
  pscanFactsArePinned,
  pvalueSummaryIsPinned,
  pvalueWitness,
  pwindowWitness,
 )
import Midgard.Lib.LedgerOutput.Proof.Raw (PFrame)
import Midgard.Lib.LedgerOutput.Proof.Stages (
  PStepResult,
  pnativeScript,
  preferenceScript,
  pscriptHash,
  pstructureAssets,
  pstructureFinish,
  pstructureHeaders,
  pstructureOptional,
  pvalueFold,
 )
import Plutarch.Prelude

-- Shared withdraw-only yield wrappers ------------------------------------------

pdescriptorYieldWith ::
  (forall s' r. Term s' (PBuiltinList PData) -> Term s' (PBuiltinList PData) -> (PDescriptorClaim s' -> Term s' r) -> Term s' r) ->
  (forall s'. PDescriptorClaim s' -> Term s' PBool) ->
  Term s (PData :--> PData :--> PUnit)
pdescriptorYieldWith dispatchFn checkFn = plam $ \dispatchersD ctx ->
  pscriptContext ctx $ \tx _redeemer purpose _purposeFields ->
    pguard (purpose #== pconstant purposeRewarding) $
      pcheck $
        dispatchFn (pasList # dispatchersD) tx checkFn

pdescriptorYield ::
  (forall s'. PDescriptorClaim s' -> Term s' PBool) ->
  Term s (PData :--> PData :--> PUnit)
pdescriptorYield = pdescriptorYieldWith pdispatchDescriptor

pstageYield ::
  Integer ->
  (forall s'. Term s' PFrame -> Term s' PData -> Term s' (PMaybe PStepResult)) ->
  Term s (PData :--> PData :--> PUnit)
pstageYield role stepFn = plam $ \dispatchersD ctx ->
  pscriptContext ctx $ \tx _redeemer purpose _purposeFields ->
    pguard (purpose #== pconstant purposeRewarding) $
      pats [txInputs, txRedeemers] tx $ \case
        [inputsD, redeemersD] ->
          pcheck $
            pdispatchStage (pasList # dispatchersD) (pconstant role) (pasList # inputsD) (pasMap # redeemersD) $ \claim ->
              plet claim.clControl $ \ctrl ->
                pattest # claim.clNextControlCbor # stepFn ctrl claim.clWitness
        _ -> perror

-- 4 Descriptor yields ----------------------------------------------------------

-- | @fraud_proofs/validation_trace/ledger_output_descriptor_datum_summary_yield.main@.
vtLoDescDatumSummaryYield :: Term s (PData :--> PData :--> PUnit)
vtLoDescDatumSummaryYield = pdescriptorYield $ \cl ->
  pdatumSummaryIsPinned # cl.dcControl # cl.dcClaimedDatumSummary

-- | @fraud_proofs/validation_trace/ledger_output_descriptor_reference_script_yield.main@.
vtLoDescReferenceScriptYield :: Term s (PData :--> PData :--> PUnit)
vtLoDescReferenceScriptYield = pdescriptorYieldWith pdispatchDescriptorDeserialise $ \cl ->
  preferenceScriptIsPinned # cl.dcControl # cl.dcDescriptorCbor

-- | @fraud_proofs/validation_trace/ledger_output_descriptor_scan_facts_yield.main@.
vtLoDescScanFactsYield :: Term s (PData :--> PData :--> PUnit)
vtLoDescScanFactsYield = pdescriptorYieldWith pdispatchDescriptorDeserialise $ \cl ->
  pscanFactsArePinned # cl.dcControl # cl.dcDescriptorCbor # cl.dcClaimedValueSummary # cl.dcClaimedDatumSummary

-- | @fraud_proofs/validation_trace/ledger_output_descriptor_value_summary_yield.main@.
vtLoDescValueSummaryYield :: Term s (PData :--> PData :--> PUnit)
vtLoDescValueSummaryYield = pdescriptorYield $ \cl ->
  pvalueSummaryIsPinned # cl.dcControl # cl.dcClaimedValueSummary

-- 8 Proof stage yields ---------------------------------------------------------

-- | @fraud_proofs/validation_trace/ledger_output_proof_structure_yield.main@ (role 0).
vtLopStructureYield :: Term s (PData :--> PData :--> PUnit)
vtLopStructureYield = pstageYield 0 $ \ctrl wit ->
  pstructureHeaders # ctrl # (pchunkWitness # wit)

-- | @fraud_proofs/validation_trace/ledger_output_proof_value_yield.main@ (role 1).
vtLopValueYield :: Term s (PData :--> PData :--> PUnit)
vtLopValueYield = pstageYield 1 $ \ctrl wit ->
  pvalueFold # ctrl # (pvalueWitness # wit)

-- | @fraud_proofs/validation_trace/ledger_output_proof_reference_script_yield.main@ (role 8).
vtLopReferenceScriptYield :: Term s (PData :--> PData :--> PUnit)
vtLopReferenceScriptYield = pstageYield 8 $ \ctrl wit ->
  preferenceScript # ctrl # (pwindowWitness # wit)

-- | @fraud_proofs/validation_trace/ledger_output_proof_script_hash_yield.main@ (role 9).
vtLopScriptHashYield :: Term s (PData :--> PData :--> PUnit)
vtLopScriptHashYield = pstageYield 9 $ \ctrl wit ->
  pscriptHash # ctrl # (pwindowWitness # wit)

-- | @fraud_proofs/validation_trace/ledger_output_proof_native_script_yield.main@ (role 10).
vtLopNativeScriptYield :: Term s (PData :--> PData :--> PUnit)
vtLopNativeScriptYield = pstageYield 10 $ \ctrl wit ->
  pnativeScript # ctrl # (pnativeWitness # wit)

-- | @fraud_proofs/validation_trace/ledger_output_proof_structure_assets_yield.main@ (role 11).
vtLopStructureAssetsYield :: Term s (PData :--> PData :--> PUnit)
vtLopStructureAssetsYield = pstageYield 11 $ \ctrl wit ->
  pstructureAssets # ctrl # (pchunkWitness # wit)

-- | @fraud_proofs/validation_trace/ledger_output_proof_structure_optional_yield.main@ (role 12).
vtLopStructureOptionalYield :: Term s (PData :--> PData :--> PUnit)
vtLopStructureOptionalYield = pstageYield 12 $ \ctrl wit ->
  pstructureOptional # ctrl # (pchunkWitness # wit)

-- | @fraud_proofs/validation_trace/ledger_output_proof_structure_finish_yield.main@ (role 13).
vtLopStructureFinishYield :: Term s (PData :--> PData :--> PUnit)
vtLopStructureFinishYield = pstageYield 13 $ \ctrl wit ->
  pstructureFinish # ctrl # (pchunkWitness # wit)
