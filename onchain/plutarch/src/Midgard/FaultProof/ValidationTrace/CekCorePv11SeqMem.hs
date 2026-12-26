{- | Wave-5 validation-trace CEK multi-step loop validators for PV11 sequence
builtins (@dropList@ 88, @indexArray@ 91) and recursive @ExMemory@ folding
(6c, arbitrary nested Plutus V3 constant types):

* @fraud_proofs/validation_trace/cek_core_staged_pv11_seq_loop.main@ ('vtCekCoreStagedPv11SeqLoop')
* @fraud_proofs/validation_trace/cek_core_semantic_memory_loop.main@ ('vtCekCoreSemanticMemoryLoop')

Both validators take the standard 2-parameter CEK core interface
@(settle_script_hash, computation_thread_policy_id)@ and preserve D2
same-name sibling-thread uniqueness via
'Midgard.Lib.Cek.SemanticChain.pcontinueLoop'.
-}
module Midgard.FaultProof.ValidationTrace.CekCorePv11SeqMem (
  vtCekCoreStagedPv11SeqLoop,
  vtCekCoreSemanticMemoryLoop,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationTrace.CekCoreCommon (
  spendCore2Unpacked,
  spendDualModeLoop,
 )
import Midgard.Lib.Cek.Machine.Core (modeBuiltin)
import Midgard.Lib.Cek.SemanticChain (pcontinueLoopUnpacked)
import Midgard.Lib.Cek.Staged.Pv11Seq (padvancePv11Seq, padvancePv11SeqFailure)
import Midgard.Lib.Cek.Staged.SemanticMemory (padvanceSemanticMemory)
import Midgard.Lib.Data (
  pat,
  pats,
  pconstrFields,
  pguard,
  (#&&),
 )
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @fraud_proofs/validation_trace/cek_core_staged_pv11_seq_loop.main@
(arm 31 \/ group 5 \/ progress 3 for @dropList@ 88 & @indexArray@ 91 success;
arm 36 \/ group 7 \/ progress 1 for @indexArray@ 91 OOB failure).
-}
vtCekCoreStagedPv11SeqLoop :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStagedPv11SeqLoop env = spendDualModeLoop env $ \isSuccess bound inner witness hop from end ->
  pif
    isSuccess
    (padvancePv11Seq # bound # inner # witness # hop # from # end)
    (padvancePv11SeqFailure # bound # witness # hop # from # end)

{- | @fraud_proofs/validation_trace/cek_core_semantic_memory_loop.main@ (6c:
resumable multi-hop recursive Plutus V3 @ExMemory@ fold over @DataNodeV1@):

* Arm @31@ \/ Group @5@ \/ Progress @3@ (reached via @cek_core_builtin_budget@
  slot @18@ with @mat = Constr 1 []@): semantic @fstPair@ (29), @sndPair@ (30),
  @headList@ (33), @tailList@ (34) on arbitrary nested types;
* Arm @41@ \/ Group @15@ \/ Progress @0@ (reached via @cek_core_step_semantic_v1@
  'Midgard.Lib.Cek.SemanticChain.pcoreGroupV2' with @material = Constr 1 []@):
  PV11 @CaseConstant@ on nested non-empty @List<T>@ and @Pair<A, B>@.
-}
vtCekCoreSemanticMemoryLoop :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreSemanticMemoryLoop env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 4, 5] (pconstrFields bound) $ \case
    [pre, armD, grpD] ->
      plet (pasInt # armD) $ \arm ->
        plet (pasInt # grpD) $ \grp ->
          plet (arm #== 31) $ \isBuiltin ->
            pguard
              ( pif
                  isBuiltin
                  (grp #== 5 #&& pasInt # pat 0 (pconstrFields pre) #== pconstant modeBuiltin)
                  (arm #== 41 #&& grp #== 15)
              )
              $ pats [2, 4] (pconstrFields action) $ \case
                [witness, hop] ->
                  pcontinueLoopUnpacked
                    env
                    settleHash
                    threadPolicy
                    proverD
                    expiryHeaderD
                    bound
                    action
                    (pif isBuiltin 3 0)
                    ownOutRef
                    txFields
                    ( \inner from end ->
                        padvanceSemanticMemory # bound # arm # inner # witness # hop # from # end
                    )
                _ -> perror
    _ -> perror
