{-# LANGUAGE LambdaCase #-}

{- | Validation-trace ledger-output-proof datum, scalar-attestation, and
span-attach withdraw yield validators (18 real blueprint validators / 36
handlers @.withdraw@ + @.else@, all @Env@-free, 1 parameter
@dispatcher_script_hashes@):

* P129 (8 datum yields): @fold_map@ (2), @finalize_frame@ (3), @head_scalar@ (4),
  @fold_list@ (6), @head_sequence@ (14), @head_map@ (15), @finish@ (19),
  @close@ (22).
* P130 (7 datum yields): @attach_integer@ (5), @advance_integer@ (7),
  @head_large_constructor@ (16), @attach_bytes@ (17), @advance_bytes@ (18),
  @large_constructor@ (20), @large_fields@ (21).
* Scalar attestation & span yields (3): @scalar_integer@ (attestation),
  @scalar_bytes@ (attestation), @span@ (23).

Off-chain decoder audit: @demo/midgard-fault-proofs/src/@ never decodes
withdraw redeemers for any of these 18 yields (every handler ignores
@_redeemer: Data@ and reads claims from the unique dispatcher spend input).
-}
module Midgard.FaultProof.ValidationTrace.LedgerOutputProofDatumYields (
  -- * Shared yield wrapper
  pstageYield,

  -- * P129 (8 datum yields)
  vtLopDatumFoldMapYield,
  vtLopDatumFinalizeFrameYield,
  vtLopDatumHeadScalarYield,
  vtLopDatumFoldListYield,
  vtLopDatumHeadSequenceYield,
  vtLopDatumHeadMapYield,
  vtLopDatumFinishYield,
  vtLopDatumCloseYield,

  -- * P130 (7 datum yields)
  vtLopDatumAttachIntegerYield,
  vtLopDatumAdvanceIntegerYield,
  vtLopDatumHeadLargeConstructorYield,
  vtLopDatumAttachBytesYield,
  vtLopDatumAdvanceBytesYield,
  vtLopDatumLargeConstructorYield,
  vtLopDatumLargeFieldsYield,

  -- * Scalar attestation & span yields (3)
  vtLopScalarIntegerYield,
  vtLopScalarBytesYield,
  vtLopSpanYield,
) where

import Midgard.Lib.Context (
  pscriptContext,
  purposeRewarding,
  txInputs,
  txRedeemers,
 )
import Midgard.Lib.Data (pats, pcheck, pevaluated, pguard)
import Midgard.Lib.LedgerOutput.Proof.Datum qualified as Datum
import Midgard.Lib.LedgerOutput.Proof.Descriptor (
  PClaim (..),
  pattest,
  pdispatchAttestation,
  pdispatchStage,
  pspanAttachWitness,
 )
import Midgard.Lib.LedgerOutput.Proof.Raw (PFrame)
import Midgard.Lib.LedgerOutput.Proof.Span qualified as Span
import Midgard.Lib.LedgerOutput.Proof.Stages (PStepResult)
import Plutarch.Prelude

-- Shared withdraw-only yield wrappers ------------------------------------------

pstageYield ::
  Integer ->
  (forall s'. Term s' PFrame -> PClaim s' -> Term s' (PMaybe PStepResult)) ->
  Term s (PData :--> PData :--> PUnit)
pstageYield role stepFn = plam $ \dispatchersD ctx ->
  pscriptContext ctx $ \tx _redeemer purpose _purposeFields ->
    pguard (purpose #== pconstant purposeRewarding) $
      pats [txInputs, txRedeemers] tx $ \case
        [inputsD, redeemersD] ->
          pcheck $
            pdispatchStage (pasList # dispatchersD) (pconstant role) (pasList # inputsD) (pasMap # redeemersD) $ \claim ->
              plet claim.clControl $ \ctrl ->
                pattest # claim.clNextControlCbor # stepFn ctrl claim
        _ -> perror

pattestationYield ::
  (forall s'. Term s' (PFrame :--> PData :--> PBool)) ->
  Term s (PData :--> PData :--> PUnit)
pattestationYield checkFn = plam $ \dispatchersD ctx ->
  pscriptContext ctx $ \tx _redeemer purpose _purposeFields ->
    pguard (purpose #== pconstant purposeRewarding) $
      pats [txInputs, txRedeemers] tx $ \case
        [inputsD, redeemersD] ->
          pcheck $
            pdispatchAttestation (pasList # dispatchersD) (pasList # inputsD) (pasMap # redeemersD) $ \claim ->
              pevaluated claim.clNextControlCbor $
                checkFn # claim.clControl # claim.clClaimedScalar
        _ -> perror

-- P129 (8 datum yields) --------------------------------------------------------

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_fold_map_yield.main@ (role 2).
vtLopDatumFoldMapYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumFoldMapYield = pstageYield 2 $ \ctrl cl -> Datum.pfoldMap # ctrl # cl.clWitness

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_finalize_frame_yield.main@ (role 3).
vtLopDatumFinalizeFrameYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumFinalizeFrameYield = pstageYield 3 $ \ctrl cl -> Datum.pfinalizeFrame # ctrl # cl.clWitness

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_head_scalar_yield.main@ (role 4).
vtLopDatumHeadScalarYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumHeadScalarYield = pstageYield 4 $ \ctrl cl -> Datum.pheadScalar # ctrl # cl.clWitness

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_fold_list_yield.main@ (role 6).
vtLopDatumFoldListYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumFoldListYield = pstageYield 6 $ \ctrl cl -> Datum.pfoldList # ctrl # cl.clWitness

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_head_sequence_yield.main@ (role 14).
vtLopDatumHeadSequenceYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumHeadSequenceYield = pstageYield 14 $ \ctrl cl -> Datum.pheadSequence # ctrl # cl.clWitness

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_head_map_yield.main@ (role 15).
vtLopDatumHeadMapYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumHeadMapYield = pstageYield 15 $ \ctrl cl -> Datum.pheadMap # ctrl # cl.clWitness

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_finish_yield.main@ (role 19).
vtLopDatumFinishYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumFinishYield = pstageYield 19 $ \ctrl cl -> Datum.pfinish # ctrl # cl.clWitness

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_close_yield.main@ (role 22).
vtLopDatumCloseYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumCloseYield = pstageYield 22 $ \ctrl cl -> Datum.pclose # ctrl # cl.clWitness

-- P130 (7 datum yields) --------------------------------------------------------

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_attach_integer_yield.main@ (role 5).
vtLopDatumAttachIntegerYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumAttachIntegerYield = pstageYield 5 $ \ctrl cl -> Datum.pattachInteger # ctrl # cl.clWitness # cl.clClaimedScalar

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_advance_integer_yield.main@ (role 7).
vtLopDatumAdvanceIntegerYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumAdvanceIntegerYield = pstageYield 7 $ \ctrl cl -> Datum.padvanceInteger # ctrl # cl.clWitness # cl.clClaimedScalar

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_head_large_constructor_yield.main@ (role 16).
vtLopDatumHeadLargeConstructorYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumHeadLargeConstructorYield = pstageYield 16 $ \ctrl cl -> Datum.pheadLargeConstructor # ctrl # cl.clWitness

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_attach_bytes_yield.main@ (role 17).
vtLopDatumAttachBytesYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumAttachBytesYield = pstageYield 17 $ \ctrl cl -> Datum.pattachBytes # ctrl # cl.clWitness # cl.clClaimedScalar

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_advance_bytes_yield.main@ (role 18).
vtLopDatumAdvanceBytesYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumAdvanceBytesYield = pstageYield 18 $ \ctrl cl -> Datum.padvanceBytes # ctrl # cl.clWitness # cl.clClaimedScalar

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_large_constructor_yield.main@ (role 20).
vtLopDatumLargeConstructorYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumLargeConstructorYield = pstageYield 20 $ \ctrl cl -> Datum.padvanceLargeConstructor # ctrl # cl.clWitness

-- | @fraud_proofs/validation_trace/ledger_output_proof_datum_large_fields_yield.main@ (role 21).
vtLopDatumLargeFieldsYield :: Term s (PData :--> PData :--> PUnit)
vtLopDatumLargeFieldsYield = pstageYield 21 $ \ctrl cl -> Datum.padvanceLargeFields # ctrl # cl.clWitness

-- Scalar attestation & span yields (3) -----------------------------------------

-- | @fraud_proofs/validation_trace/ledger_output_proof_scalar_integer_yield.main@.
vtLopScalarIntegerYield :: Term s (PData :--> PData :--> PUnit)
vtLopScalarIntegerYield = pattestationYield Datum.pintegerScalarClaimIsExact

-- | @fraud_proofs/validation_trace/ledger_output_proof_scalar_bytes_yield.main@.
vtLopScalarBytesYield :: Term s (PData :--> PData :--> PUnit)
vtLopScalarBytesYield = pattestationYield Datum.pbytesScalarClaimIsExact

-- | @fraud_proofs/validation_trace/ledger_output_proof_span_yield.main@ (role 23).
vtLopSpanYield :: Term s (PData :--> PData :--> PUnit)
vtLopSpanYield = pstageYield 23 $ \ctrl cl -> Span.pattach # ctrl # (pspanAttachWitness # cl.clWitness)
