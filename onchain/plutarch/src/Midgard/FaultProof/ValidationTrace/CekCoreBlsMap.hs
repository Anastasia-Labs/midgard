{- | Validation-trace CEK core BLS, map-conversion start, and type-failure
validators (8 of the 17 validators in P151 + P152 / 16 handlers):

* @fraud_proofs/validation_trace/cek_core_bls_budget.main@ ('vtCekCoreBlsBudget')
* @fraud_proofs/validation_trace/cek_core_bls_roots.main@ ('vtCekCoreBlsRoots')
* @fraud_proofs/validation_trace/cek_core_bls_final.main@ ('vtCekCoreBlsFinal')
* @fraud_proofs/validation_trace/cek_core_map_start_roots.main@ ('vtCekCoreMapStartRoots')
* @fraud_proofs/validation_trace/cek_core_map_start_budget.main@ ('vtCekCoreMapStartBudget')
* @fraud_proofs/validation_trace/cek_core_map_start_nodes.main@ ('vtCekCoreMapStartNodes')
* @fraud_proofs/validation_trace/cek_core_type_failure_roots.main@ ('vtCekCoreTypeFailureRoots')
* @fraud_proofs/validation_trace/cek_core_type_failure_kinds.main@ ('vtCekCoreTypeFailureKinds')

All 8 preserve D2 same-name sibling-thread uniqueness via
'Midgard.Lib.Cek.SemanticChain.pcontinueCoreUnpacked'.
-}
module Midgard.FaultProof.ValidationTrace.CekCoreBlsMap (
  -- * Shared helper (reused by "Midgard.FaultProof.ValidationTrace.CekCoreBuiltin")
  pmapCompact,

  -- * BLS finalVerify pipeline (group 8 & staged group 16)
  vtCekCoreBlsBudget,
  vtCekCoreBlsRoots,
  vtCekCoreBlsFinal,
  vtCekCoreStagedBlsFinalLoop,

  -- * Map-conversion start pipeline (group 6)
  vtCekCoreMapStartRoots,
  vtCekCoreMapStartBudget,
  vtCekCoreMapStartNodes,

  -- * Builtin type-failure pipeline (group 10)
  vtCekCoreTypeFailureRoots,
  vtCekCoreTypeFailureKinds,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationTrace.CekCoreCommon (
  pactionWitness,
  ppostHaltBuiltinFailure,
  ppostReturnBuiltin,
  spendCore2Unpacked,
 )
import Midgard.Lib.Cek.Budget (
  pbuiltinArgumentCount,
  ppv10ArgumentCount,
 )
import Midgard.Lib.Cek.Builtin (
  pargumentsRoot,
  pruntimeArgumentsRoot,
 )
import Midgard.Lib.Cek.Builtin.Bls (pverifyAuthenticatedBlsFinalFast, pverifyBlsExpressionRootsFast)
import Midgard.Lib.Cek.Builtin.Direct (maxDirectBuiltinRevealedPayloadBytes)
import Midgard.Lib.Cek.Builtin.Scalar (
  pbuiltinArgumentsAreWellTyped,
  presultRoot,
  prevealedRuntimePayloadBytes,
 )
import Midgard.Lib.Cek.Builtin.Semantic.Core (pcompactSemanticValue)
import Midgard.Lib.Cek.Machine (pverifyAuthenticatedMapConversionNodesWith)
import Midgard.Lib.Cek.Proof (
  emptySequenceRoot,
  phashBlsMillerLoopValue,
  phashBuiltinValue,
  psequenceNode,
 )
import Midgard.Lib.Cek.SemanticChain (
  pcontinueCoreUnpacked,
  pcontinueLoopUnpacked,
  pdecodeBuiltinSuccess,
  pmapItemFast,
 )
import Midgard.Lib.Cek.Staged.BlsFinal (padvanceBlsFinal)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  pnonEmpty,
  (#&&),
 )
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Shared helpers ---------------------------------------------------------------

-- | Map 'pcompactSemanticValue' over a list of @ValueWitnessV1@.
pmapCompact :: Term s (PBuiltinList PData :--> PBuiltinList PData)
pmapCompact = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) $ \x rest ->
    pconsBuiltin # (pcompactSemanticValue # x) # (self # rest)

-- | Unpack constructor 37 (@BuiltinBlsFinal@) fields @[leftRoot, rightRoot, left, right, result]@.
withBlsFinalWitness ::
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
withBlsFinalWitness witness k =
  pconstr witness $ \wTag wFs ->
    pguard (wTag #== 37) $
      pfieldsN 5 wFs $ \case
        [lrD, rrD, lD, rD, resD] -> \wMore -> pnoMore wMore (k lrD rrD lD rD resD)
        _ -> \_ -> perror

-- | Unpack constructor 39 (@BuiltinTypeFailure@) fields @(tag, arguments)@.
withTypeFailureWitness ::
  Term s PData ->
  (Term s PInteger -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
withTypeFailureWitness witness k =
  pconstr witness $ \wTag wFs ->
    pguard (wTag #== 39) $
      pfieldsN 2 wFs $ \case
        [tagD, argsD] -> \wMore -> pnoMore wMore (k (pasInt # tagD) (pasList # argsD))
        _ -> \_ -> perror

-- Compile-time budget of bls12_381_finalVerify (tag 70): matches cek-core-bls-budget.ak
finalVerifyCpu, finalVerifyMem :: Integer
finalVerifyCpu = 333849714
finalVerifyMem = 1

-- BLS finalVerify pipeline (group 8) -------------------------------------------

{- | @fraud_proofs/validation_trace/cek_core_bls_budget.main@ (group 8, progress 0).
Hashes the two @BlsMillerLoopValue@ roots directly without constructing an
intermediate @ValueWitnessV1@ list or linking @pargumentsRoot@ / @pdirectBuiltinBudget@.
-}
vtCekCoreBlsBudget :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreBlsBudget env = spendCore2Unpacked $ \finalHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 2, 5, 7] (pconstrFields bound) $ \case
    [pre, post, grpD, facts] ->
      pguard (pasInt # grpD #== 8) $
        withBlsFinalWitness (pactionWitness action) $ \lrD rrD _ _ resD ->
          plet (phashBlsMillerLoopValue # (pasByteStr # lrD)) $ \lVal ->
            plet (phashBlsMillerLoopValue # (pasByteStr # rrD)) $ \rVal ->
              plet (psequenceNode # rVal # (psequenceNode # lVal # pconstant emptySequenceRoot # 1) # 2) $ \argsR ->
                pguard
                  ( pasByteStr # pat 2 (pconstrFields pre) #== phashBuiltinValue # 70 # 0 # 2 # argsR
                      #&& ppostReturnBuiltin # pre # post # (presultRoot # resD) # pconstant finalVerifyCpu # pconstant finalVerifyMem
                  )
                  $ pcontinueCoreUnpacked env finalHash threadPolicy proverD expiryHeaderD bound action 0 facts ownOutRef txFields
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_bls_roots.main@ (group 8, progress 1).
vtCekCoreBlsRoots :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreBlsRoots env = spendCore2Unpacked $ \finalHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [5, 7] (pconstrFields bound) $ \case
    [grpD, facts] ->
      pguard (pasInt # grpD #== 8) $
        withBlsFinalWitness (pactionWitness action) $ \lrD rrD lD rD _ ->
          pguard (pverifyBlsExpressionRootsFast # lD # rD # (pasByteStr # lrD) # (pasByteStr # rrD)) $
            pcontinueCoreUnpacked env finalHash threadPolicy proverD expiryHeaderD bound action 1 facts ownOutRef txFields
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_bls_final.main@ (group 8, progress 2).
vtCekCoreBlsFinal :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreBlsFinal env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [5, 7] (pconstrFields bound) $ \case
    [grpD, facts] ->
      pguard (pasInt # grpD #== 8) $
        withBlsFinalWitness (pactionWitness action) $ \_ _ lD rD resD ->
          pguard (pverifyAuthenticatedBlsFinalFast # lD # rD # resD) $
            pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 2 facts ownOutRef txFields
    _ -> perror

{- | @fraud_proofs/validation_trace/cek_core_staged_bls_final_loop.main@
(arm 37, group 16, progress 0 -> 1). Multi-hop DAG folding, native @<= 20@-leaf
finish, and exact $F_{p^{12}}$ Miller loop + 6-stage Final Exponentiation
fallback for @bls12_381_finalVerify@.
-}
vtCekCoreStagedBlsFinalLoop :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreStagedBlsFinalLoop env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [4, 5] (pconstrFields bound) $ \case
    [armD, grpD] ->
      pguard (pasInt # armD #== 37 #&& pasInt # grpD #== 16) $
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
              0
              ownOutRef
              txFields
              (\_ from end -> padvanceBlsFinal # bound # witness # hop # from # end)
          _ -> perror
    _ -> perror

-- Map-conversion start pipeline (group 6) --------------------------------------

-- | @fraud_proofs/validation_trace/cek_core_map_start_roots.main@ (group 6, progress 0).
vtCekCoreMapStartRoots :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreMapStartRoots env = spendCore2Unpacked $ \budgetHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 4, 5] (pconstrFields bound) $ \case
    [pre, armD, grpD] ->
      pguard (pasInt # grpD #== 6) $
        pfieldsN 4 (pconstrFields (pdecodeBuiltinSuccess # (pasInt # armD) # pactionWitness action)) $ \case
          [tagD, argsD, resD, _] -> \_ ->
            plet (pasInt # tagD) $ \tag ->
              plet (pmapCompact # (pasList # argsD)) $ \compArgs ->
                plet (pcompactSemanticValue # resD) $ \compRes ->
                  pargumentsRoot # compArgs # plam
                    ( \root count ->
                        pguard
                          ( count #== ppv10ArgumentCount # tag
                              #&& pasByteStr # pat 2 (pconstrFields pre) #== phashBuiltinValue # tag # 0 # count # root
                          )
                          $ plet (pconstrOf 0 [plistData # compArgs, compRes, pconstant (Constr 0 [])])
                          $ \nextFacts ->
                            pcontinueCoreUnpacked env budgetHash threadPolicy proverD expiryHeaderD bound action 0 nextFacts ownOutRef txFields
                    )
          _ -> \_ -> perror
    _ -> perror

{- | @fraud_proofs/validation_trace/cek_core_map_start_budget.main@ (group 6, progress 1).
Only @mapData@ (tag 38 -> 68,246 CPU / 32 mem) and @unMapData@ (tag 43 ->
24,623 CPU / 32 mem) enter group 6; inlining the 2-tag constant budget avoids
linking the full 87-tag 'pdirectBuiltinBudget' table and inline constant decoding.
-}
vtCekCoreMapStartBudget :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreMapStartBudget env = spendCore2Unpacked $ \nodesHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [5] (pconstrFields bound) $ \case
    [grpD] ->
      pguard (pasInt # grpD #== 6) $
        pmapItemFast bound (pactionWitness action) $ \tag argsD resD _ _ ->
          pnonEmpty (pasList # argsD) $ \a0 rest ->
            pnoMore rest $
              pconstr a0 $ \aTag aFs ->
                pguard (aTag #== 1 #&& 0 #<= pasInt # pat 2 aFs) $
                  plet (pif (tag #== 38) 68246 (pguard (tag #== 43) 24623)) $ \cpu ->
                    plet (pconstrOf 0 [argsD, resD, pconstrOf 0 [pI cpu, pI 32]]) $ \nextFacts ->
                      pcontinueCoreUnpacked env nodesHash threadPolicy proverD expiryHeaderD bound action 1 nextFacts ownOutRef txFields
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_map_start_nodes.main@ (group 6, progress 2).
vtCekCoreMapStartNodes :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreMapStartNodes env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 2, 5, 7] (pconstrFields bound) $ \case
    [pre, post, grpD, facts] ->
      pguard (pasInt # grpD #== 6) $
        pmapItemFast bound (pactionWitness action) $ \tag argsD resD matD budget ->
          pguard (pverifyAuthenticatedMapConversionNodesWith True # pre # post # tag # (pasList # argsD) # resD # matD # budget) $
            pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 2 facts ownOutRef txFields
    _ -> perror

-- Builtin type-failure pipeline (group 10) -------------------------------------

-- | @fraud_proofs/validation_trace/cek_core_type_failure_roots.main@ (group 10, progress 0).
vtCekCoreTypeFailureRoots :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreTypeFailureRoots env = spendCore2Unpacked $ \kindsHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [1, 2, 5, 7] (pconstrFields bound) $ \case
    [pre, post, grpD, facts] ->
      pguard (pasInt # grpD #== 10) $
        withTypeFailureWitness (pactionWitness action) $ \tag args ->
          pguard (prevealedRuntimePayloadBytes # args #<= pconstant maxDirectBuiltinRevealedPayloadBytes) $
            pruntimeArgumentsRoot # args # plam
              ( \root count ->
                  pguard
                    ( count #== pbuiltinArgumentCount # tag
                        #&& pasByteStr # pat 2 (pconstrFields pre) #== phashBuiltinValue # tag # 0 # count # root
                        #&& ppostHaltBuiltinFailure # pre # post # 0 # 0
                    )
                    $ pcontinueCoreUnpacked env kindsHash threadPolicy proverD expiryHeaderD bound action 0 facts ownOutRef txFields
              )
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_type_failure_kinds.main@ (group 10, progress 1).
vtCekCoreTypeFailureKinds :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreTypeFailureKinds env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [5, 7] (pconstrFields bound) $ \case
    [grpD, facts] ->
      pguard (pasInt # grpD #== 10) $
        withTypeFailureWitness (pactionWitness action) $ \tag args ->
          pguard (pinvert (pbuiltinArgumentsAreWellTyped # tag # args)) $
            pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 1 facts ownOutRef txFields
    _ -> perror
