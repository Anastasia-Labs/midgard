{- | Validation-trace CEK core staged builtin & loop validators
(P160, 6 validators / 12 handlers):

* @fraud_proofs/validation_trace/cek_core_staged_bytes.main@ ('vtCekCoreStagedBytes')
* @fraud_proofs/validation_trace/cek_core_staged_conversion.main@ ('vtCekCoreStagedConversion')
* @fraud_proofs/validation_trace/cek_core_staged_failure.main@ ('vtCekCoreStagedFailure')
* @fraud_proofs/validation_trace/cek_core_staged_integer.main@ ('vtCekCoreStagedInteger')
* @fraud_proofs/validation_trace/cek_core_staged_product.main@ ('vtCekCoreStagedProduct')
* @fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main@ ('vtCekCoreStagedWriteBitsLoop')

All 6 preserve D2 same-name sibling-thread uniqueness via
'Midgard.Lib.Cek.SemanticChain.pcontinueCore' /
'Midgard.Lib.Cek.SemanticChain.pcontinueLoop'.
-}
module Midgard.FaultProof.ValidationTrace.CekCoreStaged (
  vtCekCoreStagedBytes,
  vtCekCoreStagedConversion,
  vtCekCoreStagedFailure,
  vtCekCoreStagedInteger,
  vtCekCoreStagedProduct,
  vtCekCoreStagedWriteBitsLoop,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationTrace.CekCoreCommon (
  pactionWitness,
  ppostHaltBuiltinFailure,
  pwithFailureWitness36,
  spendCore2Unpacked,
  spendDualModeLoop,
 )
import Midgard.Lib.Cek.SemanticChain (pcontinueCoreUnpacked, pcontinueLoopUnpacked)
import Midgard.Lib.Cek.Staged.Arm (
  pstagedFailureBudget,
  pverifyStagedBytes,
  pverifyStagedConversion,
  pverifyStagedInteger,
 )
import Midgard.Lib.Cek.Staged.Loops (
  padvanceWriteBits,
  padvanceWriteBitsFailure,
 )
import Midgard.Lib.Cek.Staged.Product (padvanceProduct)
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pconstrFields,
  pguard,
 )
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @fraud_proofs/validation_trace/cek_core_staged_bytes.main@ (group 5, progress 3).
vtCekCoreStagedBytes :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStagedBytes env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [5, 7] (pconstrFields bound) $ \case
    [grpD, facts] ->
      pguard (pasInt # grpD #== 5) $
        pguard (pverifyStagedBytes # bound # pactionWitness action # (pasList # pat txReferenceInputs txFields)) $
          pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 3 facts ownOutRef txFields
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_staged_conversion.main@ (group 5, progress 3).
vtCekCoreStagedConversion :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStagedConversion env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [5, 7] (pconstrFields bound) $ \case
    [grpD, facts] ->
      pguard (pasInt # grpD #== 5) $
        pguard (pverifyStagedConversion # bound # pactionWitness action # (pasList # pat txReferenceInputs txFields)) $
          pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 3 facts ownOutRef txFields
    _ -> perror

{- | @fraud_proofs/validation_trace/cek_core_staged_failure.main@ (group 7, progress 1).
Uses CPS 'pstagedFailureBudget' + field-by-field 'ppostHaltBuiltinFailure' to
avoid allocating @BuiltinBudgetV1@ or @MachineStateV1@ and avoid @equalsData@.
-}
vtCekCoreStagedFailure :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStagedFailure env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 2, 5, 7] (pconstrFields bound) $ \case
    [pre, post, grpD, facts] ->
      pguard (pasInt # grpD #== 7) $
        pwithFailureWitness36 (pactionWitness action) $ \tag args mat ->
          pstagedFailureBudget # tag # args # mat # (pasList # pat txReferenceInputs txFields) # plam
            ( \cpu mem ->
                pguard (ppostHaltBuiltinFailure # pre # post # cpu # mem) $
                  pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 1 facts ownOutRef txFields
            )
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_staged_integer.main@ (group 5, progress 3).
vtCekCoreStagedInteger :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStagedInteger env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [5, 7] (pconstrFields bound) $ \case
    [grpD, facts] ->
      pguard (pasInt # grpD #== 5) $
        pguard (pverifyStagedInteger # bound # pactionWitness action # (pasList # pat txReferenceInputs txFields)) $
          pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 3 facts ownOutRef txFields
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_staged_product.main@ (group 5, progress 3).
vtCekCoreStagedProduct :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStagedProduct env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [4, 5] (pconstrFields bound) $ \case
    [armD, grpD] ->
      pguard (pasInt # grpD #== 5) $
        plet (pasInt # armD) $ \arm ->
          plet (pactionWitness action) $ \witness ->
            plet (pasList # pat txReferenceInputs txFields) $ \refInputs ->
              pcontinueLoopUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 3 ownOutRef txFields $ \inner from end ->
                padvanceProduct # arm # inner # witness # refInputs # from # end
    _ -> perror

{- | @fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main@
(arm 31 / group 5 / progress 3 for success; arm 36 / group 7 / progress 1 for
failure).
-}
vtCekCoreStagedWriteBitsLoop :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStagedWriteBitsLoop env = spendDualModeLoop env $ \isSuccess bound inner witness hop from end ->
  pif
    isSuccess
    (padvanceWriteBits # bound # inner # hop # from # end)
    (padvanceWriteBitsFailure # bound # witness # hop # from # end)
