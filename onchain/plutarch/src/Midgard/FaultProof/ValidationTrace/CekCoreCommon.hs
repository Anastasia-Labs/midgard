{- | Shared spend-validator skeletons for the @validation_trace/cek_core_*@
validators (P148 + P149 + P150 + P160, and reusable for Batch 2 P151 + P152).

Every validator routes thread continuation through
'Midgard.Lib.Cek.SemanticChain.pcontinueCoreUnpacked' or
'Midgard.Lib.Cek.SemanticChain.pcontinueLoopUnpacked', which enforce:

* **D2 (same-name sibling-thread uniqueness)**: via
  'Midgard.FaultProof.Thread.pthreadInput', rejecting transactions that spend
  two inputs carrying the same computation-thread token name;
* **Witness binding**: @blake2b_256(serialiseData(action.witness)) == bound.witness_hash@;
* **Prover authorization & thread fee cap**: @ProverOnly@ + @thread_fee@ value rule.

Off-chain decoder audit: @demo/@ scripts only construct/decode @CoreDatum@ and
reference-input staging datums, never spend redeemers. All spend redeemers
route @Cancel@ / @ReleaseToExpiry@ (tag 0) to @thread_expiry_v1@ via
'Midgard.FaultProof.ValidationTrace.Resolution.pwithVtSpendUnpacked' and
@Continue@ (tag 1) to the validator body.
-}
module Midgard.FaultProof.ValidationTrace.CekCoreCommon (
  -- * Spend-context unpackers
  spendCoreBodyUnpacked,
  spendCore2Unpacked,
  spendSemanticItem,
  spendDualModeLoop,

  -- * Shared bound/witness/post helpers
  pboundField,
  pactionWitness,
  pwithFailureWitness36,
  ppostReturnBuiltin,
  ppostHaltBuiltinFailure,
  ppostBoundReturn,
  ppostBoundHalt,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationTrace.Resolution (pwithVtSpendUnpacked)
import Midgard.Lib.Cek.Machine.Core (
  errorBuiltinFailure,
  modeBuiltin,
  modeHaltError,
  modeReturn,
  ppostIs,
 )
import Midgard.Lib.Cek.Proof.Machine (
  emptyContinuationRoot,
  emptyEnvironmentRoot,
  errorTermRoot,
 )
import Midgard.Lib.Cek.SemanticChain (
  pcontinueCoreUnpacked,
  pcontinueLoopUnpacked,
  psemanticItemFast,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pconstr,
  pconstrFields,
  pfieldsN,
  pguard,
  pnoMore,
  (#&&),
 )
import Plutarch.Prelude hiding ((#&&), (#||))

-- | Field indices of @CoreBound@: @[prepared, pre, post, witness_hash, arm, group, progress, facts]@.
pboundField :: Integer -> Term s PData -> Term s PData
pboundField i bound = pat i (pconstrFields bound)

-- | Extract @witness@ (field 2) from @VerifyArm@ / @LoopArm@ / @SerialiseHop@ / @WriteBitsHop@.
pactionWitness :: Term s PData -> Term s PData
pactionWitness action = pat 2 (pconstrFields action)

{- | Unpacked spend wrapper via 'pwithVtSpendUnpacked': hands
@(txFields, ownOutRef, proverD, expiryHeaderD, bound, action)@ to @k@ with zero
re-unpacking of @StepDatum@.
-}
spendCoreBodyUnpacked ::
  Term s PByteString ->
  Term s PData ->
  ( Term s (PBuiltinList PData) ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PBool
  ) ->
  Term s PUnit
spendCoreBodyUnpacked = pwithVtSpendUnpacked

{- | Unpacked two-parameter CEK core spend validator
@(next_script_hash, computation_thread_policy_id)@ backed by 'pwithVtSpendUnpacked'.
-}
spendCore2Unpacked ::
  ( Term s PByteString ->
    Term s PByteString ->
    Term s (PBuiltinList PData) ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PBool
  ) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
spendCore2Unpacked body = plam $ \nextHashD threadPolicyD ctx ->
  plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
    spendCoreBodyUnpacked threadPolicy ctx $ \txFields ownOutRef proverD expiryHeaderD bound action ->
      body (pasByteStr # nextHashD) threadPolicy txFields ownOutRef proverD expiryHeaderD bound action

{- | Shared validator skeleton for the 7 @cek_core_semantic_*@ arms that verify
group 5, unpack @chain.semantic_item(bound, action.witness)@, run a semantic
builtin verifier, and continue at progress 3 with @bound.facts@.
-}
spendSemanticItem ::
  Env ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Term s PData -> Term s PBool) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
spendSemanticItem env verify = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [5, 7] (pconstrFields bound) $ \case
    [grpD, facts] ->
      pguard (pasInt # grpD #== 5) $
        psemanticItemFast bound (pactionWitness action) $ \tag args res mat ->
          pguard (verify tag args res mat) $
            pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 3 facts ownOutRef txFields
    _ -> perror

{- | Shared dual-mode staged loop validator skeleton (arm 31 / group 5 /
progress 3 for success; arm 36 / group 7 / progress 1 for failure). Shares a
single compiled 'pcontinueLoopUnpacked' call across both arms and passes the
5-field hop action directly without reallocating @LoopArm@.
-}
spendDualModeLoop ::
  Env ->
  ( Term s PBool ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s (PMaybe (PPair PInteger PData)) ->
    Term s PInteger ->
    Term s (PMaybe PData)
  ) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
spendDualModeLoop env advance = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 4, 5] (pconstrFields bound) $ \case
    [pre, armD, grpD] ->
      pguard (pasInt # pat 0 (pconstrFields pre) #== pconstant modeBuiltin) $
        plet (pasInt # armD) $ \arm ->
          plet (pasInt # grpD) $ \grp ->
            plet (arm #== 31) $ \isSuccess ->
              pguard (pif isSuccess (grp #== 5) (arm #== 36 #&& grp #== 7)) $
                pats [2, 4] (pconstrFields action) $ \case
                  [witness, hop] ->
                    pcontinueLoopUnpacked
                      env
                      settleHash
                      threadPolicy
                      proverD
                      expiryHeaderD
                      bound
                      action
                      (pif isSuccess 3 1)
                      ownOutRef
                      txFields
                      (\inner from end -> advance isSuccess bound inner witness hop from end)
                  _ -> perror
    _ -> perror

{- | Unpack constructor 36 (@BuiltinSemanticFailure { tag, arguments, material }@)
from @action.witness@.
-}
pwithFailureWitness36 ::
  Term s PData ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Term s r) ->
  Term s r
pwithFailureWitness36 witness k =
  pconstr witness $ \wTag wFs ->
    pguard (wTag #== 36) $
      pfieldsN 3 wFs $ \case
        [tagD, argsD, matD] -> \wMore ->
          pnoMore wMore (k (pasInt # tagD) (pasList # argsD) matD)
        _ -> \_ -> perror

{- | Compare @post@ field-by-field against
@exact_state(pre, mode_return, result_root, empty_environment_root_v1, pre.continuation_root, 0, cpuDelta, memDelta)@
without allocating @MachineStateV1@ or calling @equalsData@.
-}
ppostReturnBuiltin :: Term s (PData :--> PData :--> PByteString :--> PInteger :--> PInteger :--> PBool)
ppostReturnBuiltin = phoistAcyclic $ plam $ \pre post resRoot cpuDelta memDelta ->
  pats [1, 4, 6, 7] (pconstrFields pre) $ \case
    [execIdxD, contD, cpuD, memD] ->
      ppostIs
        # post
        # pconstant modeReturn
        # (pasInt # execIdxD)
        # resRoot
        # pconstant emptyEnvironmentRoot
        # (pasByteStr # contD)
        # 0
        # (pasInt # cpuD + cpuDelta)
        # (pasInt # memD + memDelta)
    _ -> perror

{- | Compare @post@ field-by-field against
@exact_state(pre, mode_halt_error, hash_error_term_v1(), empty_environment_root_v1, empty_continuation_root_v1, error_builtin_failure, cpuDelta, memDelta)@
without allocating a @MachineStateV1@ constructor or calling @equalsData@.
-}
ppostHaltBuiltinFailure :: Term s (PData :--> PData :--> PInteger :--> PInteger :--> PBool)
ppostHaltBuiltinFailure = phoistAcyclic $ plam $ \pre post cpuDelta memDelta ->
  pats [1, 6, 7] (pconstrFields pre) $ \case
    [execIdxD, cpuD, memD] ->
      ppostIs
        # post
        # pconstant modeHaltError
        # (pasInt # execIdxD)
        # pconstant errorTermRoot
        # pconstant emptyEnvironmentRoot
        # pconstant emptyContinuationRoot
        # pconstant errorBuiltinFailure
        # (pasInt # cpuD + cpuDelta)
        # (pasInt # memD + memDelta)
    _ -> perror

-- | Verify @bound.post@ matches @mode_return@ with @resRoot@ and @(cpu, mem)@.
-- Left un-hoisted so callers ('pfinalReturn', 'Pv11ExpMod', 'Pv11Msm') fuse it
-- directly into their own hoisted post-check without an extra wrapper lambda.
ppostBoundReturn :: Term s (PData :--> PByteString :--> PInteger :--> PInteger :--> PBool)
ppostBoundReturn = plam $ \bound resRoot bCpu bMem ->
  pats [1, 2] (pconstrFields bound) $ \case
    [pre, post] -> ppostReturnBuiltin # pre # post # resRoot # bCpu # bMem
    _ -> perror

-- | Verify @bound.post@ matches @mode_halt_error@ / @error_builtin_failure@ with @(cpu, mem)@.
-- Left un-hoisted so callers fuse it directly into their own hoisted post-check.
ppostBoundHalt :: Term s (PData :--> PInteger :--> PInteger :--> PBool)
ppostBoundHalt = plam $ \bound bCpu bMem ->
  pats [1, 2] (pconstrFields bound) $ \case
    [pre, post] -> ppostHaltBuiltinFailure # pre # post # bCpu # bMem
    _ -> perror
