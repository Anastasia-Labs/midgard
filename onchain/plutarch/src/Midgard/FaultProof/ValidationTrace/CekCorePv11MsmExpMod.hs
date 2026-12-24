{- | Validation-trace CEK core PV11 staged builtin validators for
@bls12_381_G{1,2}_multiScalarMul@ (tags 92/93) and @expModInteger@ (tag 87):

* @fraud_proofs/validation_trace/cek_core_staged_msm_loop.main@
  ('vtCekCoreStagedMsmLoop'): dual-mode resumable loop via
  'Midgard.Lib.Cek.SemanticChain.pcontinueLoop' (arm 31 / group 5 / progress 3
  for success; arm 36 / group 7 / progress 1 for out-of-bound scalar failure).
* @fraud_proofs/validation_trace/cek_core_staged_expmod_gcd.main@
  ('vtCekCoreStagedExpModGcd'): dual-mode single-hop verifier via
  'Midgard.Lib.Cek.SemanticChain.pcontinueCore' (arm 31 / group 5 / progress 3
  for compacted-operand success including O(1) @m == 1@; arm 36 / group 7 /
  progress 1 for O(1) @e < 0 && gcd(b, m) > 1@ divisor-certificate failure).

Both preserve D2 same-name sibling-thread uniqueness, prover authorization,
thread fee caps, and witness-hash binding through 'pcontinueLoop' /
'pcontinueCore'.
-}
module Midgard.FaultProof.ValidationTrace.CekCorePv11MsmExpMod (
  vtCekCoreStagedMsmLoop,
  vtCekCoreStagedExpModGcd,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationTrace.CekCoreCommon (
  pactionWitness,
  spendCore2Unpacked,
  spendDualModeLoop,
 )
import Midgard.Lib.Cek.Machine.Core (modeBuiltin)
import Midgard.Lib.Cek.SemanticChain (pcontinueCoreUnpacked)
import Midgard.Lib.Cek.Staged.Pv11ExpMod (
  pverifyExpModGcdFailure,
  pverifyExpModSuccess,
 )
import Midgard.Lib.Cek.Staged.Pv11Msm (
  padvanceMsm,
  padvanceMsmFailure,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pconstrFields,
  pguard,
  (#&&),
 )
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @fraud_proofs/validation_trace/cek_core_staged_msm_loop.main@
(2 script parameters: @settle_script_hash@, @computation_thread_policy_id@;
arm 31 / group 5 / progress 3 for success; arm 36 / group 7 / progress 1 for
failure).
-}
vtCekCoreStagedMsmLoop :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStagedMsmLoop env = spendDualModeLoop env $ \isSuccess bound inner witness hop from end ->
  pif
    isSuccess
    (padvanceMsm # bound # inner # witness # hop # from # end)
    (padvanceMsmFailure # bound # witness # hop # from # end)

{- | @fraud_proofs/validation_trace/cek_core_staged_expmod_gcd.main@
(2 script parameters: @settle_script_hash@, @computation_thread_policy_id@;
arm 31 / group 5 / progress 3 for compacted-operand success; arm 36 / group 7 /
progress 1 for @e < 0 && gcd(b, m) > 1@ failure). Shares a single compiled
'pcontinueCoreUnpacked' call across both arms.
-}
vtCekCoreStagedExpModGcd :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStagedExpModGcd env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 4, 5, 7] (pconstrFields bound) $ \case
    [pre, armD, grpD, facts] ->
      pguard (pasInt # pat 0 (pconstrFields pre) #== pconstant modeBuiltin) $
        plet (pasInt # armD) $ \arm ->
          plet (pasInt # grpD) $ \grp ->
            plet (arm #== 31) $ \isSuccess ->
              pguard (pif isSuccess (grp #== 5) (arm #== 36 #&& grp #== 7)) $
                plet (pactionWitness action) $ \witness ->
                  pguard
                    ( pif
                        isSuccess
                        (pverifyExpModSuccess # bound # facts # witness)
                        (pverifyExpModGcdFailure # bound # witness)
                    )
                    $ pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action (pif isSuccess 3 1) facts ownOutRef txFields
    _ -> perror
