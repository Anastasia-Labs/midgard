{- | Validation-trace CEK core semantic builtin & serialise-loop validators
(P149 + P150, 11 validators / 22 handlers):

* @fraud_proofs/validation_trace/cek_core_semantic_failure_material.main@ ('vtCekCoreSemanticFailureMaterial')
* @fraud_proofs/validation_trace/cek_core_semantic_choose.main@ ('vtCekCoreSemanticChoose')
* @fraud_proofs/validation_trace/cek_core_semantic_data_construct.main@ ('vtCekCoreSemanticDataConstruct')
* @fraud_proofs/validation_trace/cek_core_semantic_data_misc.main@ ('vtCekCoreSemanticDataMisc')
* @fraud_proofs/validation_trace/cek_core_semantic_data_scalar.main@ ('vtCekCoreSemanticDataScalar')
* @fraud_proofs/validation_trace/cek_core_semantic_list_construct.main@ ('vtCekCoreSemanticListConstruct')
* @fraud_proofs/validation_trace/cek_core_semantic_list_select.main@ ('vtCekCoreSemanticListSelect')
* @fraud_proofs/validation_trace/cek_core_semantic_pair.main@ ('vtCekCoreSemanticPair')
* @fraud_proofs/validation_trace/cek_core_semantic_result.main@ ('vtCekCoreSemanticResult')
* @fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main@ ('vtCekCoreSemanticFailureRoots')
* @fraud_proofs/validation_trace/cek_core_semantic_serialise_loop.main@ ('vtCekCoreSemanticSerialiseLoop')

All 11 preserve D2 same-name sibling-thread uniqueness via
'Midgard.Lib.Cek.SemanticChain.pcontinueCore' /
'Midgard.Lib.Cek.SemanticChain.pcontinueLoop'.
-}
module Midgard.FaultProof.ValidationTrace.CekCoreSemantic (
  vtCekCoreSemanticFailureMaterial,
  vtCekCoreSemanticChoose,
  vtCekCoreSemanticDataConstruct,
  vtCekCoreSemanticDataMisc,
  vtCekCoreSemanticDataScalar,
  vtCekCoreSemanticListConstruct,
  vtCekCoreSemanticListSelect,
  vtCekCoreSemanticPair,
  vtCekCoreSemanticResult,
  vtCekCoreSemanticFailureRoots,
  vtCekCoreSemanticSerialiseLoop,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationTrace.CekCoreCommon (
  pactionWitness,
  pboundField,
  ppostHaltBuiltinFailure,
  pwithFailureWitness36,
  spendCore2Unpacked,
  spendCoreBodyUnpacked,
  spendSemanticItem,
 )
import Midgard.Lib.Cek.Budget (pbuiltinArgumentCount)
import Midgard.Lib.Cek.Builtin (pargumentsRoot)
import Midgard.Lib.Cek.Builtin.Scalar (presultRoot)
import Midgard.Lib.Cek.Builtin.Semantic (
  pverifySemanticChooseOrTraceCompacted,
  pverifySemanticDataConstruct,
  pverifySemanticDataMisc,
  pverifySemanticDataScalarOrValueCompacted,
  pverifySemanticFailureMaterialV2,
  pverifySemanticListConstructCompacted,
  pverifySemanticListSelectOrArrayCompacted,
  pverifySemanticPairCompacted,
 )
import Midgard.Lib.Cek.Builtin.Semantic.Core (pcompactSemanticValue)
import Midgard.Lib.Cek.Constant (pdecodeConstantWitness, psemanticMemorySize)
import Midgard.Lib.Cek.Proof (phashBuiltinValue)
import Midgard.Lib.Cek.SemanticChain (
  pcontinueCoreUnpacked,
  pcontinueLoopUnpacked,
  pdecodeBuiltinSuccess,
 )
import Midgard.Lib.Cek.Staged.Loops (padvanceSerialise)
import Midgard.Lib.Cek.Staged.Pv11ExpMod (pexpModBudget)
import Midgard.Lib.Context (pindexFrom0, txReferenceInputs)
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
  (#/=),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pB)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @fraud_proofs/validation_trace/cek_core_semantic_failure_material.main@ (group 7, progress 1).
vtCekCoreSemanticFailureMaterial :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreSemanticFailureMaterial env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [5, 7] (pconstrFields bound) $ \case
    [grpD, facts] ->
      pguard (pasInt # grpD #== 7) $
        pwithFailureWitness36 (pactionWitness action) $ \tag args mat ->
          pguard (pverifySemanticFailureMaterialV2 # tag # args # mat) $
            pcontinueCoreUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 1 facts ownOutRef txFields
    _ -> perror

-- | @fraud_proofs/validation_trace/cek_core_semantic_choose.main@ (group 5, progress 3).
vtCekCoreSemanticChoose :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreSemanticChoose env = spendSemanticItem env $ \tag args res mat ->
  pverifySemanticChooseOrTraceCompacted # tag # args # res # mat

-- | @fraud_proofs/validation_trace/cek_core_semantic_data_construct.main@ (group 5, progress 3).
vtCekCoreSemanticDataConstruct :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreSemanticDataConstruct env = spendSemanticItem env $ \tag args res mat ->
  pverifySemanticDataConstruct # tag # args # res # mat

-- | @fraud_proofs/validation_trace/cek_core_semantic_data_misc.main@ (group 5, progress 3).
vtCekCoreSemanticDataMisc :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreSemanticDataMisc env = spendSemanticItem env $ \tag args res mat ->
  pverifySemanticDataMisc # tag # args # res # mat

-- | @fraud_proofs/validation_trace/cek_core_semantic_data_scalar.main@ (group 5, progress 3).
vtCekCoreSemanticDataScalar :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreSemanticDataScalar env = spendSemanticItem env $ \tag args res mat ->
  pverifySemanticDataScalarOrValueCompacted # tag # args # res # mat

-- | @fraud_proofs/validation_trace/cek_core_semantic_list_construct.main@ (group 5, progress 3).
vtCekCoreSemanticListConstruct :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreSemanticListConstruct env = spendSemanticItem env $ \tag args res mat ->
  pverifySemanticListConstructCompacted # tag # args # res # mat

-- | @fraud_proofs/validation_trace/cek_core_semantic_list_select.main@ (group 5, progress 3).
vtCekCoreSemanticListSelect :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreSemanticListSelect env = spendSemanticItem env $ \tag args res mat ->
  pverifySemanticListSelectOrArrayCompacted # tag # args # res # mat

-- | @fraud_proofs/validation_trace/cek_core_semantic_pair.main@ (group 5, progress 3).
vtCekCoreSemanticPair :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreSemanticPair env = spendSemanticItem env $ \tag args res mat ->
  pverifySemanticPairCompacted # tag # args # res # mat

{- | @fraud_proofs/validation_trace/cek_core_semantic_result.main@ (group 5, progress 1).
Promotes @SemanticArguments@ into @SemanticRoots@, preserving @BuiltinRoots@
declaration field order @[arguments_root, arguments_count, result_root, builtin_root]@.
-}
vtCekCoreSemanticResult :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreSemanticResult env = spendCore2Unpacked $ \budgetHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pats [4, 5, 7] (pconstrFields bound) $ \case
    [armD, grpD, facts] ->
      pguard (pasInt # grpD #== 5) $
        plet (pdecodeBuiltinSuccess # (pasInt # armD) # pactionWitness action) $ \raw ->
          pconstr facts $ \fTag fFs ->
            pguard (fTag #== 0) $
              pfieldsN 4 fFs $ \case
                [argsRootD, argsCountD, builtinRootD, priorArgsD] -> \fMore ->
                  pnoMore fMore $
                    plet (pcompactSemanticValue # pat 2 (pconstrFields raw)) $ \res ->
                      plet (pconstrOf 0 [argsRootD, argsCountD, pB (presultRoot # res), builtinRootD]) $ \roots ->
                        plet (pconstrOf 0 [roots, priorArgsD, res]) $ \nextFacts ->
                          pcontinueCoreUnpacked env budgetHash threadPolicy proverD expiryHeaderD bound action 1 nextFacts ownOutRef txFields
                _ -> \_ -> perror
    _ -> perror

{- | @fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main@
(2 script parameters: @failure_script_hashes: List<ScriptHash>@,
@computation_thread_policy_id@; group 7, progress 0).

Dispatches @failure_script_hashes@ by slot:

* @0@: @cek_core_semantic_failure_material@ (tags @26..51@, @56@, @59@, @60@ with @msg.memory <= 8192@, @63@, @66@, @67@ with @msg.memory <= 8192@, and @87@ with @mat@ tag @0@)
* @1@: @cek_core_staged_failure@ (@< 26@, @52@, @53@, @60@/@67@ with @msg.memory > 8192@, @71..86@ except @writeBits@ @<= 512@ words)
* @2@: @cek_core_staged_write_bits_loop@ (@80@ with @iTag == 1 && mem <= 512@)
* @3@: @cek_core_staged_msm_loop@ (@92@, @93@)
* @4@: @cek_core_staged_pv11_seq_loop@ (@91@)
* @5@: @cek_core_staged_pv11_value_coin_loop@ (@94@, @100@)
* @6@: @cek_core_staged_pv11_value_map_loop@ (@96@, @97@, @99@)
* @7@: @cek_core_staged_expmod_gcd@ (@87@ with @mat@ tag @1@; budget deferred to @cek_core_staged_expmod_gcd@)
-}
vtCekCoreSemanticFailureRoots :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreSemanticFailureRoots env = plam $ \failureHashesD threadPolicyD ctx ->
  plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
    spendCoreBodyUnpacked threadPolicy ctx $ \txFields ownOutRef proverD expiryHeaderD bound action ->
      pats [1, 2, 5, 7] (pconstrFields bound) $ \case
        [pre, post, grpD, facts] ->
          pguard (pasInt # grpD #== 7) $
            pwithFailureWitness36 (pactionWitness action) $ \tag args mat ->
              pargumentsRoot # args # plam
                ( \root count ->
                    pguard (count #== pbuiltinArgumentCount # tag) $
                      pguard (pasByteStr # pat 2 (pconstrFields pre) #== phashBuiltinValue # tag # 0 # count # root) $
                        plet
                          ( pif
                              ( tag #< 26
                                  #|| tag #== 52
                                  #|| tag #== 53
                                  #|| (71 #<= tag #&& tag #<= 86)
                              )
                              ( pif
                                  (tag #== 80)
                                  ( pfieldsN 3 args $ \case
                                      [inp, _, _] -> \aMore ->
                                        pnoMore aMore $
                                          pconstr inp $ \iTag iFs ->
                                            pif (iTag #== 1 #&& pasInt # pat 2 iFs #<= 512) 2 1
                                      _ -> \_ -> perror
                                  )
                                  1
                              )
                              ( pif
                                  (tag #< 87)
                                  ( pif
                                      (tag #== 60 #|| tag #== 67)
                                      ( pfieldsN 2 args $ \case
                                          [msg, _] -> \aMore ->
                                            pnoMore aMore $
                                              pconstr msg $ \mTag mFs ->
                                                pif (mTag #== 1 #&& 8192 #< pasInt # pat 2 mFs) 1 0
                                          _ -> \_ -> perror
                                      )
                                      0
                                  )
                                  ( pcaseInt
                                      (tag - 87)
                                      [ pconstr mat (\mTag _ -> pcaseInt mTag [0, 7]) -- 87: expModInteger
                                      , perror -- 88: dropList (total)
                                      , perror -- 89: lengthOfArray (total)
                                      , perror -- 90: listToArray (total)
                                      , 4 -- 91: indexArray
                                      , 3 -- 92: G1_multiScalarMul
                                      , 3 -- 93: G2_multiScalarMul
                                      , 5 -- 94: insertCoin
                                      , perror -- 95: lookupCoin (total)
                                      , 6 -- 96: unionValue
                                      , 6 -- 97: valueContains
                                      , perror -- 98: valueData (total)
                                      , 6 -- 99: unValueData
                                      , 5 -- 100: scaleValue
                                      ]
                                  )
                              )
                          )
                          $ \slot ->
                            pguard
                              ( slot #/= 0
                                  #|| pif
                                    (tag #< 56 #|| tag #== 59 #|| tag #== 66)
                                    (ppostHaltBuiltinFailure # pre # post # 0 # 0)
                                    ( plet
                                        ( plam $ \v ->
                                            pconstr v $ \i fs ->
                                              pcaseInt
                                                i
                                                [ pdecodeConstantWitness (pat 0 fs) (\t p -> psemanticMemorySize # t # p)
                                                , pasInt # pat 2 fs
                                                ]
                                        )
                                        $ \argMem ->
                                          plet (plam $ \cpu mem -> ppostHaltBuiltinFailure # pre # post # cpu # mem) $ \haltWith ->
                                            pif
                                              (tag #== 87)
                                              ( pfieldsN 3 args $ \case
                                                  [a0, a1, a2] -> \aMore ->
                                                    pnoMore aMore $
                                                      pexpModBudget # (argMem # a0) # (argMem # a1) # (argMem # a2) # haltWith
                                                  _ -> \_ -> perror
                                              )
                                              ( pfieldsN 2 args $ \case
                                                  [a0, _] -> \aMore ->
                                                    pnoMore aMore $
                                                      plet (argMem # a0) $ \x ->
                                                        pif
                                                          (tag #== 56)
                                                          (haltWith # (76433006 + x * 8868) # 18)
                                                          ( pif
                                                              (tag #== 60)
                                                              (haltWith # (52538055 + x * 3756) # 18)
                                                              ( pif
                                                                  (tag #== 63)
                                                                  (haltWith # (158221314 + x * 26549) # 36)
                                                                  ( pguard (tag #== 67) $
                                                                      haltWith # (166917843 + x * 4307) # 36
                                                                  )
                                                              )
                                                          )
                                                  _ -> \_ -> perror
                                              )
                                    )
                              )
                              $ plet (pasByteStr # pindexFrom0 slot (pasList # failureHashesD))
                              $ \nextHash ->
                                pcontinueCoreUnpacked env nextHash threadPolicy proverD expiryHeaderD bound action 0 facts ownOutRef txFields
                )
        _ -> perror

{- | @fraud_proofs/validation_trace/cek_core_semantic_serialise_loop.main@
(P150, group 5, progress 3). Passes the 5-field @SerialiseHop@ action directly
to 'pcontinueLoopUnpacked' without reallocating a 4-field @LoopArm@ wrapper.
-}
vtCekCoreSemanticSerialiseLoop :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekCoreSemanticSerialiseLoop env = spendCore2Unpacked $ \settleHash threadPolicy txFields ownOutRef proverD expiryHeaderD bound action ->
  pguard (pasInt # pboundField 5 bound #== 5) $
    plet (pat 4 (pconstrFields action)) $ \hop ->
      plet (pasList # pat txReferenceInputs txFields) $ \refInputs ->
        pcontinueLoopUnpacked env settleHash threadPolicy proverD expiryHeaderD bound action 3 ownOutRef txFields $ \inner from end ->
          padvanceSerialise # inner # hop # refInputs # from # end
