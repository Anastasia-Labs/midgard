{- | Validation-trace CEK core direct/semantic builtin roots & budgets, direct
semantics, known/uncompress failures, and PV11 builtin validators (9 of the 17
validators in P151 + P152 / 18 handlers):

* @fraud_proofs/validation_trace/cek_core_direct_scalar.main@ ('vtCekCoreDirectScalar')
* @fraud_proofs/validation_trace/cek_core_direct_structured.main@ ('vtCekCoreDirectStructured')
* @fraud_proofs/validation_trace/cek_core_failure_known.main@ ('vtCekCoreFailureKnown')
* @fraud_proofs/validation_trace/cek_core_failure_bls_uncompress.main@ ('vtCekCoreFailureBlsUncompress')
* @fraud_proofs/validation_trace/cek_core_failure_budget.main@ ('vtCekCoreFailureBudget')
* @fraud_proofs/validation_trace/cek_core_pv11_budget.main@ ('vtCekCorePv11Budget')
* @fraud_proofs/validation_trace/cek_core_pv11_semantics.main@ ('vtCekCorePv11Semantics')
* @fraud_proofs/validation_trace/cek_core_builtin_roots.main@ ('vtCekCoreBuiltinRoots')
* @fraud_proofs/validation_trace/cek_core_builtin_budget.main@ ('vtCekCoreBuiltinBudget')

All 9 preserve D2 same-name sibling-thread uniqueness via
'Midgard.Lib.Cek.SemanticChain.pcontinueCore'.
-}
module Midgard.FaultProof.ValidationTrace.CekCoreBuiltin (
  -- * Direct builtin semantics (groups 3 & 4)
  vtCekCoreDirectScalar,
  vtCekCoreDirectStructured,

  -- * Known & BLS-uncompress failure pipeline (groups 9 & 12)
  vtCekCoreFailureKnown,
  vtCekCoreFailureBlsUncompress,
  vtCekCoreFailureBudget,

  -- * Protocol version 11 builtins (groups 13 & 14)
  vtCekCorePv11Budget,
  vtCekCorePv11Semantics,

  -- * Direct & semantic builtin roots + budget dispatcher
  vtCekCoreBuiltinRoots,
  vtCekCoreBuiltinBudget,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationTrace.CekCoreBlsMap (
  pmapCompact,
 )
import Midgard.FaultProof.ValidationTrace.CekCoreCommon (
  pactionWitness,
  ppostHaltBuiltinFailure,
  ppostReturnBuiltin,
  spendCore2Unpacked,
  spendCoreBodyUnpacked,
 )
import Midgard.Lib.Cek.Budget (
  pauthenticatedBuiltinFailureBudget,
  pbuiltinArgumentCount,
  pdirectBuiltinBudget,
  ppv11DirectBudgetFast,
  ppv11FailureBudgetFast,
  pstagedBuiltinBudgetV2,
 )
import Midgard.Lib.Cek.Builtin (pargumentsRoot)
import Midgard.Lib.Cek.Builtin.Direct (
  pverifyDirectScalarSemanticsFast,
  pverifyDirectStructuredSemanticsFast,
  pverifyPv11SemanticsFast,
 )
import Midgard.Lib.Cek.Builtin.Failure (
  pverifyBlsUncompressFailure,
  pverifyDirectBuiltinFailure,
  pverifyPv11BuiltinFailure,
 )
import Midgard.Lib.Cek.Builtin.Scalar (presultRoot)
import Midgard.Lib.Cek.Machine.Core (modeBuiltin)
import Midgard.Lib.Cek.Proof (phashBuiltinValue)
import Midgard.Lib.Cek.SemanticChain (
  pcontinueCoreUnpacked,
  pdecodeBuiltinSuccess,
  psemanticGroupV2,
  psemanticItemFast,
 )
import Midgard.Lib.Context (pindexFrom0)
import Midgard.Lib.Data (
  pat,
  pats,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | Unpack constructor 38 (@BuiltinFailure@) fields @(tag, arguments)@.
withFailureWitness38 ::
  Term s PData ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
withFailureWitness38 witness k =
  pconstr witness $ \wTag wFs ->
    pguard (wTag #== 38) $
      pfieldsN 2 wFs $ \case
        [tagD, argsD] -> \wMore -> pnoMore wMore (k (pasInt # tagD) (pasList # argsD))
        _ -> \_ -> perror

-- Direct builtin semantics (groups 3 & 4) --------------------------------------

-- | @fraud_proofs/validation_trace/cek_core_direct_scalar.main@ (group 3, progress 2).
vtCekCoreDirectScalar :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreDirectScalar env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [4, 5, 7] (pconstrFields bound) $ \case
    [armD, grpD, facts] ->
      pguard (pasInt # grpD #== 3) $
        pfieldsN 4 (pconstrFields (pdecodeBuiltinSuccess # (pasInt # armD) # pactionWitness action)) $ \case
          [tagD, argsD, resD, _] -> \_ ->
            pguard (pverifyDirectScalarSemanticsFast # (pasInt # tagD) # (pasList # argsD) # resD) $
              pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 2 facts ownOutRef txFields
          _ -> \_ -> perror
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_direct_structured.main@ (group 4, progress 2).
vtCekCoreDirectStructured :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreDirectStructured env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [4, 5, 7] (pconstrFields bound) $ \case
    [armD, grpD, facts] ->
      pguard (pasInt # grpD #== 4) $
        pfieldsN 4 (pconstrFields (pdecodeBuiltinSuccess # (pasInt # armD) # pactionWitness action)) $ \case
          [tagD, argsD, resD, _] -> \_ ->
            pguard (pverifyDirectStructuredSemanticsFast # (pasInt # tagD) # (pasList # argsD) # resD) $
              pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 2 facts ownOutRef txFields
          _ -> \_ -> perror
    _ -> perror

-- Known & BLS-uncompress failure pipeline (groups 9 & 12) ----------------------

-- | @fraud_proofs/validation_trace/cek_core_failure_known.main@ (group 9, progress 0).
vtCekCoreFailureKnown :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreFailureKnown env = spendCore2Unpacked $ \budgetHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 5, 7] (pconstrFields bound) $ \case
    [pre, grpD, facts] ->
      pguard (pasInt # grpD #== 9) $
        withFailureWitness38 (pactionWitness action) $ \tag args ->
          pguard (pverifyDirectBuiltinFailure # tag # (pasByteStr # pat 2 (pconstrFields pre)) # args) $
            pcontinueCoreUnpacked env budgetHash threadPolicy proverD expiryHeaderD bound action 0 facts ownOutRef txFields
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_failure_bls_uncompress.main@ (group 12, progress 0).
vtCekCoreFailureBlsUncompress :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreFailureBlsUncompress env = spendCore2Unpacked $ \budgetHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 5, 7] (pconstrFields bound) $ \case
    [pre, grpD, facts] ->
      pguard (pasInt # grpD #== 12) $
        withFailureWitness38 (pactionWitness action) $ \tag args ->
          pguard (pverifyBlsUncompressFailure # tag # (pasByteStr # pat 2 (pconstrFields pre)) # args) $
            pcontinueCoreUnpacked env budgetHash threadPolicy proverD expiryHeaderD bound action 0 facts ownOutRef txFields
    _ -> perror

{- | @fraud_proofs/validation_trace/cek_core_failure_budget.main@ (progress 1).
Like Aiken, does not check @bound.group@ because only groups 9 and 12 route here.
-}
vtCekCoreFailureBudget :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreFailureBudget env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 2, 7] (pconstrFields bound) $ \case
    [pre, post, facts] ->
      withFailureWitness38 (pactionWitness action) $ \tag args ->
        pauthenticatedBuiltinFailureBudget # tag # args # plam
          ( \cpu mem ->
              pguard (ppostHaltBuiltinFailure # pre # post # cpu # mem) $
                pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 1 facts ownOutRef txFields
          )
    _ -> perror

-- Protocol version 11 builtins (groups 13 & 14) --------------------------------

{- | @fraud_proofs/validation_trace/cek_core_pv11_budget.main@
(group 13 progress 1 for success; group 14 progress 0 for failure).
-}
vtCekCorePv11Budget :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCorePv11Budget env = spendCore2Unpacked $ \semHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 2, 5, 7] (pconstrFields bound) $ \case
    [pre, post, grpD, facts] ->
      plet (pasInt # grpD) $ \grp ->
        plet (grp #== 13) $ \isSuccess ->
          pguard (isSuccess #|| grp #== 14) $
            pfieldsN 2 (pconstrFields (pactionWitness action)) $ \case
              [tagD, argsD] -> \_ ->
                plet (pasInt # tagD) $ \tag ->
                  plet (pasList # argsD) $ \args ->
                    pguard
                      ( pif
                          isSuccess
                          ( pconstr facts $ \rTag rFs ->
                              pguard (rTag #== 0) $
                                pfieldsN 4 rFs $ \case
                                  [_, _, resRootD, _] -> \rMore ->
                                    pnoMore rMore $
                                      ppv11DirectBudgetFast # tag # args # plam
                                        ( \cpu mem ->
                                            ppostReturnBuiltin # pre # post # (pasByteStr # resRootD) # cpu # mem
                                        )
                                  _ -> \_ -> perror
                          )
                          ( ppv11FailureBudgetFast # tag # args # plam
                              ( \cpu mem ->
                                  ppostHaltBuiltinFailure # pre # post # cpu # mem
                              )
                          )
                      )
                      $ pcontinueCoreUnpacked env semHash threadPolicy proverD expiryHeaderD bound action (pif isSuccess 1 0) facts ownOutRef txFields
              _ -> \_ -> perror
    _ -> perror

{- | @fraud_proofs/validation_trace/cek_core_pv11_semantics.main@
(group 13 progress 2 for success; group 14 progress 1 for failure).
-}
vtCekCorePv11Semantics :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCorePv11Semantics env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 5, 7] (pconstrFields bound) $ \case
    [pre, grpD, facts] ->
      plet (pasInt # grpD) $ \grp ->
        plet (grp #== 13) $ \isSuccess ->
          pguard (isSuccess #|| grp #== 14) $
            pfieldsN 2 (pconstrFields (pactionWitness action)) $ \case
              [tagD, argsD] -> \rest ->
                plet (pasInt # tagD) $ \tag ->
                  plet (pasList # argsD) $ \args ->
                    pguard
                      ( pif
                          isSuccess
                          ( pnonEmpty rest $ \resD more ->
                              pnoMore more (pverifyPv11SemanticsFast # tag # args # resD)
                          )
                          (pverifyPv11BuiltinFailure # tag # (pasByteStr # pat 2 (pconstrFields pre)) # args)
                      )
                      $ pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action (pif isSuccess 2 1) facts ownOutRef txFields
              _ -> \_ -> perror
    _ -> perror

-- Direct & semantic builtin roots + budget dispatcher --------------------------

{- | @fraud_proofs/validation_trace/cek_core_builtin_roots.main@ (progress 0).
Arm 30 allows groups 3, 4, 13 (outputs @BuiltinRoots@ with @result_root@ at
field 2 and @builtin_root@ at field 3); arm 31 allows group 5 (compacts
arguments and outputs @SemanticArguments@).
-}
vtCekCoreBuiltinRoots :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreBuiltinRoots env = spendCore2Unpacked $ \budgetHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 4, 5] (pconstrFields bound) $ \case
    [pre, armD, grpD] ->
      plet (pasInt # armD) $ \arm ->
        plet (pasInt # grpD) $ \grp ->
          pguard (pif (arm #== 30) (grp #== 3 #|| grp #== 4 #|| grp #== 13) (grp #== 5)) $
            pats [0, 2] (pconstrFields pre) $ \case
              [modeD, focusD] ->
                pguard (pasInt # modeD #== pconstant modeBuiltin) $
                  pfieldsN 4 (pconstrFields (pdecodeBuiltinSuccess # arm # pactionWitness action)) $ \case
                    [tagD, rawArgsD, rawResD, _] -> \_ ->
                      plet (pasInt # tagD) $ \tag ->
                        plet (arm #== 31) $ \isSem ->
                          plet (pif isSem (pmapCompact # (pasList # rawArgsD)) (pasList # rawArgsD)) $ \args ->
                            pargumentsRoot # args # plam
                              ( \argsRoot count ->
                                  plet (phashBuiltinValue # tag # 0 # count # argsRoot) $ \builtinRoot ->
                                    pguard (count #== pbuiltinArgumentCount # tag #&& pasByteStr # focusD #== builtinRoot) $
                                      plet
                                        ( pif
                                            isSem
                                            (pconstrOf 0 [pB argsRoot, pI count, pB builtinRoot, plistData # args])
                                            (pconstrOf 0 [pB argsRoot, pI count, pB (presultRoot # rawResD), pB builtinRoot])
                                        )
                                        $ \nextFacts ->
                                          pcontinueCoreUnpacked env budgetHash threadPolicy proverD expiryHeaderD bound action 0 nextFacts ownOutRef txFields
                              )
                    _ -> \_ -> perror
              _ -> perror
    _ -> perror

{- | @fraud_proofs/validation_trace/cek_core_builtin_budget.main@
(2 script parameters: @semantics_script_hashes: List<ScriptHash>@,
@computation_thread_policy_id@; progress 1 for direct arm 30, progress 2 for
semantic arm 31).
-}
vtCekCoreBuiltinBudget :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreBuiltinBudget env = plam $ \semHashesD threadPolicyD ctx ->
  plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
    spendCoreBodyUnpacked threadPolicy ctx $ \txFields ownOutRef proverD expiryHeaderD bound action ->
      pats [1, 2, 4, 5, 7] (pconstrFields bound) $ \case
        [pre, post, armD, grpD, facts] ->
          plet (pasInt # armD) $ \arm ->
            plet (pasInt # grpD) $ \grp ->
              pguard
                ( pif (arm #== 30) (grp #== 3 #|| grp #== 4) (grp #== 5)
                    #&& pasInt # pat 0 (pconstrFields pre) #== pconstant modeBuiltin
                )
                $ plet (arm #== 31)
                $ \isSem ->
                  plet (pactionWitness action) $ \witness ->
                    plet
                      ( plam $ \tag args resD matD ->
                          pguard
                            ( (isSem #&& (tag #== 80 #|| (87 #<= tag #&& tag #/= 89 #&& tag #/= 90 #&& tag #/= 98)))
                                #|| plet
                                  ( pif
                                      isSem
                                      (pasByteStr # pat 2 (pconstrFields (pat 0 (pconstrFields facts))))
                                      ( pconstr facts $ \rTag rFs ->
                                          pguard (rTag #== 0) $
                                            pfieldsN 4 rFs $ \case
                                              [_, _, rrD, _] -> \rMore -> pnoMore rMore (pasByteStr # rrD)
                                              _ -> \_ -> perror
                                      )
                                  )
                                  ( \resRoot ->
                                      pif
                                        isSem
                                        (pstagedBuiltinBudgetV2 # tag # args # resD # plam (\cpu mem -> ppostReturnBuiltin # pre # post # resRoot # cpu # mem))
                                        (pdirectBuiltinBudget # tag # args # plam (\cpu mem -> ppostReturnBuiltin # pre # post # resRoot # cpu # mem))
                                  )
                            )
                            $ plet
                              ( pif
                                  isSem
                                  ( pif
                                      ( (tag #== 29 #|| tag #== 30 #|| tag #== 33 #|| tag #== 34)
                                          #&& pconstr matD (\mTag _ -> mTag #== 1)
                                      )
                                      18
                                      (psemanticGroupV2 # tag)
                                  )
                                  0
                              )
                            $ \semGrp ->
                              plet (pasByteStr # pindexFrom0 semGrp (pasList # semHashesD)) $ \nextHash ->
                                pcontinueCoreUnpacked env nextHash threadPolicy proverD expiryHeaderD bound action (pif isSem 2 1) facts ownOutRef txFields
                      )
                      $ \runBudget ->
                        pif
                          isSem
                          (psemanticItemFast bound witness $ \tag args resD matD -> runBudget # tag # args # resD # matD)
                          ( pfieldsN 4 (pconstrFields (pdecodeBuiltinSuccess # arm # witness)) $ \case
                              [tagD, argsD, resD, matD] -> \_ ->
                                runBudget # (pasInt # tagD) # (pasList # argsD) # resD # matD
                              _ -> \_ -> perror
                          )
        _ -> perror
