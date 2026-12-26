{- | Return, case-selection, and case-application step verifiers of
@onchain/aiken/lib/midgard/cek-machine-v1.ak@ (part of K147, final slice 2 of 2,
lines 1024–1919, paired with "Midgard.Lib.Cek.Machine"):

* return-arm helpers: @verify_return_empty@ (:1024),
  @verify_return_apply_argument@ (:1053), @verify_return_apply_lambda@ (:1079),
  @verify_return_apply_builtin@ (:1115), @verify_return_apply_invalid@ (:1168),
  @verify_return_apply_value_lambda@ (:1185),
  @verify_return_apply_value_builtin@ (:1223),
  @verify_return_apply_value_invalid@ (:1278), @verify_return_force_delay@
  (:1296), @verify_return_force_builtin@ (:1322), @verify_return_force_invalid@
  (:1361), @verify_return_constr_next@ (:1375), @verify_return_constr_done@
  (:1437), @verify_return_case_constr@ (:1481), @verify_return_case_invalid@
  (:1532);
* exported step verifiers: @verify_return_case_constant@ (:1561),
  @verify_return_step@ (:1608, tags @13..27@), @verify_case_select_step@
  (:1784, tag @28@), @verify_case_apply_step@ (:1859, tag @29@).

Every exported function takes values a fraud-proof script read from a redeemer
or datum and keeps every check and short-circuit order of its Aiken function on
values of the Aiken types. On @Data@ of another shape, records are read by
position.

All post-state comparisons run field-by-field through 'ppostIs' without
allocating intermediate @MachineStateV1@ constructors or calling @equalsData@.
'pverifyReturnStep' unpacks @pre@ once across its 15 contiguous witness tags
(@13..27@) via @pcaseInt (tag - 13)@ and shares post-state helpers across the
paired apply-function and apply-value arms.
-}
module Midgard.Lib.Cek.Machine.Return (
  -- * Exported step verifiers
  pverifyReturnCaseConstant,
  pverifyReturnStep,
  pverifyCaseSelectStep,
  pverifyCaseApplyStep,

  -- * Unhoisted dispatch bodies (for 'Midgard.Lib.Cek.Machine.pverifyCoreStep')
  verifyReturnCaseConstant,
  verifyReturnStep,
  verifyCaseSelectStep,
  verifyCaseApplyStep,
) where

import Midgard.Lib.Cek.Builtin.Semantic.Core (pcaseConstantSelection)
import Midgard.Lib.Cek.Machine.Core (
  errorCaseBranchMissing,
  errorInvalidApplication,
  errorInvalidCaseScrutinee,
  errorInvalidForce,
  errorNonUnitHalt,
  errorNonconstantHalt,
  modeBuiltin,
  modeCaseApply,
  modeCaseSelect,
  modeCompute,
  modeHaltError,
  modeHaltSuccess,
  modeReturn,
  pbuiltinArgumentCount,
  pbuiltinForceCount,
  penvironmentSummaryLength,
  penvironmentSummaryMatches,
  plinkedSequenceRootIsWellFormed,
  plinkedSequenceTailIsWellFormed,
  ppostIs,
  pvalueIsCaseScrutinee,
  pvalueIsDelayOrForceableBuiltin,
  pvalueIsLambdaOrBuiltin,
  pvalueWitnessHash,
  unitTypeRoot,
 )
import Midgard.Lib.Cek.Proof (
  emptySequenceRoot,
  phashBuiltinValue,
  phashConstrValue,
  phashDelayValue,
  phashLambdaValue,
 )
import Midgard.Lib.Cek.Proof.Machine (
  emptyContinuationRoot,
  emptyEnvironmentRoot,
  errorTermRoot,
  phashApplyArgumentContinuation,
  phashApplyFunctionContinuation,
  phashApplyValueContinuation,
  phashCaseApplyContinuation,
  phashCaseContinuation,
  phashCaseSelectContinuation,
  phashConstrContinuation,
  phashEnvironmentNode,
  phashForceContinuation,
  phashSequenceNode,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pinvert,
  (#&&),
 )
import Plutarch.Prelude hiding ((#&&), (#||))

-- Shared pre-state unpack & zero-delta post matchers ----------------------------

withPreNoAux ::
  Term s PData ->
  ( Term s PInteger ->
    Term s PByteString ->
    Term s PByteString ->
    Term s PInteger ->
    Term s PInteger ->
    Term s r
  ) ->
  Term s r
withPreNoAux pre k =
  pats [1, 2, 4, 6, 7] (pconstrFields pre) $ \case
    [execIdxD, focusD, contD, cpuD, memD] ->
      k (pasInt # execIdxD) (pasByteStr # focusD) (pasByteStr # contD) (pasInt # cpuD) (pasInt # memD)
    _ -> perror

-- | Zero-delta exact post state matcher for pre-state fields @(execIdx, cpu, mem)@.
zeroPost ::
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PBool
zeroPost post execIdx cpu mem mode focus env cont aux =
  ppostIs # post # mode # execIdx # focus # env # cont # aux # cpu # mem

-- | Zero-delta halt-error post state matcher.
zeroErrorPost :: Term s PData -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PBool
zeroErrorPost post execIdx cpu mem reason =
  ppostIs
    # post
    # pconstant modeHaltError
    # execIdx
    # pconstant errorTermRoot
    # pconstant emptyEnvironmentRoot
    # pconstant emptyContinuationRoot
    # reason
    # cpu
    # mem

-- Shared return-arm bodies (taking unpacked pre fields and local post helpers) --

type ZeroPostFn s =
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PBool

type ZeroErrorFn s = Term s PInteger -> Term s PBool

returnEmpty ::
  ZeroPostFn s ->
  ZeroErrorFn s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PBool
returnEmpty zp ze focus cont value =
  cont #== pconstant emptyContinuationRoot
    #&& focus #== pvalueWitnessHash # value
    #&& pconstr value
      ( \tag fs ->
          pif
            (tag #== 0)
            ( pif
                (pasByteStr # pat 0 fs #== pconstant unitTypeRoot)
                (zp (pconstant modeHaltSuccess) focus (pconstant emptyEnvironmentRoot) (pconstant emptyContinuationRoot) 0)
                (ze (pconstant errorNonUnitHalt))
            )
            (ze (pconstant errorNonconstantHalt))
      )

returnApplyArgument ::
  ZeroPostFn s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
returnApplyArgument zp focus cont arg capEnv t =
  cont #== phashApplyArgumentContinuation # arg # capEnv # t
    #&& zp (pconstant modeCompute) arg capEnv (phashApplyFunctionContinuation # focus # t) 0

applyLambdaBody ::
  ZeroPostFn s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PBool
applyLambdaBody zp argVal body closureEnv closureSummary t =
  zp
    (pconstant modeCompute)
    body
    (phashEnvironmentNode # argVal # closureEnv # (penvironmentSummaryLength # closureSummary + 1))
    t
    0

applyBuiltinBody ::
  ZeroPostFn s ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
applyBuiltinBody zp argVal tag forces nextCount reqArgs argsRoot t =
  zp
    (pif (nextCount #== reqArgs) (pconstant modeBuiltin) (pconstant modeReturn))
    (phashBuiltinValue # tag # forces # nextCount # (phashSequenceNode # argVal # argsRoot # nextCount))
    (pconstant emptyEnvironmentRoot)
    t
    0

returnApplyLambda ::
  (Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PData -> Term s PByteString -> Term s PBool) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PBool
returnApplyLambda lamCore focus cont body closureEnv closureSummary t =
  penvironmentSummaryMatches # closureEnv # closureSummary
    #&& cont #== phashApplyFunctionContinuation # (phashLambdaValue # body # closureEnv) # t
    #&& lamCore focus body closureEnv closureSummary t

returnApplyBuiltin ::
  (Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PByteString -> Term s PBool) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
returnApplyBuiltin builtinCore focus cont tag forces argsCount argsRoot t =
  plet (pbuiltinArgumentCount # tag) $ \reqArgs ->
    plet (argsCount + 1) $ \nextCount ->
      forces #== 0
        #&& 0 #<= argsCount
        #&& argsCount #< reqArgs
        #&& cont #== phashApplyFunctionContinuation # (phashBuiltinValue # tag # forces # argsCount # argsRoot) # t
        #&& builtinCore focus tag forces nextCount reqArgs argsRoot t

returnApplyInvalid ::
  ZeroErrorFn s ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PBool
returnApplyInvalid ze cont fn t =
  pinvert (pvalueIsLambdaOrBuiltin # fn)
    #&& cont #== phashApplyFunctionContinuation # (pvalueWitnessHash # fn) # t
    #&& ze (pconstant errorInvalidApplication)

returnApplyValueLambda ::
  (Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PData -> Term s PByteString -> Term s PBool) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PBool
returnApplyValueLambda lamCore focus cont arg body closureEnv closureSummary t =
  penvironmentSummaryMatches # closureEnv # closureSummary
    #&& focus #== phashLambdaValue # body # closureEnv
    #&& cont #== phashApplyValueContinuation # arg # t
    #&& lamCore arg body closureEnv closureSummary t

returnApplyValueBuiltin ::
  (Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PByteString -> Term s PBool) ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
returnApplyValueBuiltin builtinCore focus cont arg tag forces argsCount argsRoot t =
  plet (pbuiltinArgumentCount # tag) $ \reqArgs ->
    plet (argsCount + 1) $ \nextCount ->
      forces #== 0
        #&& 0 #<= argsCount
        #&& argsCount #< reqArgs
        #&& focus #== phashBuiltinValue # tag # forces # argsCount # argsRoot
        #&& cont #== phashApplyValueContinuation # arg # t
        #&& builtinCore arg tag forces nextCount reqArgs argsRoot t

returnApplyValueInvalid ::
  ZeroErrorFn s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PBool
returnApplyValueInvalid ze focus cont arg fn t =
  pinvert (pvalueIsLambdaOrBuiltin # fn)
    #&& focus #== pvalueWitnessHash # fn
    #&& cont #== phashApplyValueContinuation # arg # t
    #&& ze (pconstant errorInvalidApplication)

returnForceDelay ::
  ZeroPostFn s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
returnForceDelay zp focus cont body closureEnv t =
  focus #== phashDelayValue # body # closureEnv
    #&& cont #== phashForceContinuation # t
    #&& zp (pconstant modeCompute) body closureEnv t 0

returnForceBuiltin ::
  ZeroPostFn s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
returnForceBuiltin zp focus cont tag forces argsCount argsRoot t =
  0 #< forces
    #&& forces #<= pbuiltinForceCount # tag
    #&& focus #== phashBuiltinValue # tag # forces # argsCount # argsRoot
    #&& cont #== phashForceContinuation # t
    #&& zp
      (pconstant modeReturn)
      (phashBuiltinValue # tag # (forces - 1) # argsCount # argsRoot)
      (pconstant emptyEnvironmentRoot)
      t
      0

returnForceInvalid ::
  ZeroErrorFn s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PBool
returnForceInvalid ze focus cont value t =
  pinvert (pvalueIsDelayOrForceableBuiltin # value)
    #&& focus #== pvalueWitnessHash # value
    #&& cont #== phashForceContinuation # t
    #&& ze (pconstant errorInvalidForce)

returnConstrNext ::
  ZeroPostFn s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
returnConstrNext zp focus cont tag remCount nextTerm remTail valCount valRoot capEnv t =
  0 #< remCount
    #&& 0 #<= valCount
    #&& plinkedSequenceRootIsWellFormed # valRoot # valCount
    #&& plinkedSequenceTailIsWellFormed # remTail # remCount
    #&& cont
      #== phashConstrContinuation
        # tag
        # remCount
        # (phashSequenceNode # nextTerm # remTail # remCount)
        # valCount
        # valRoot
        # capEnv
        # t
    #&& plet (valCount + 1)
      ( \nextValCount ->
          zp
            (pconstant modeCompute)
            nextTerm
            capEnv
            ( phashConstrContinuation
                # tag
                # (remCount - 1)
                # remTail
                # nextValCount
                # (phashSequenceNode # focus # valRoot # nextValCount)
                # capEnv
                # t
            )
            0
      )

returnConstrDone ::
  ZeroPostFn s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
returnConstrDone zp focus cont tag valCount valRoot capEnv t =
  0 #<= valCount
    #&& plinkedSequenceRootIsWellFormed # valRoot # valCount
    #&& cont #== phashConstrContinuation # tag # 0 # pconstant emptySequenceRoot # valCount # valRoot # capEnv # t
    #&& plet (valCount + 1)
      ( \nextValCount ->
          zp
            (pconstant modeReturn)
            (phashConstrValue # tag # nextValCount # (phashSequenceNode # focus # valRoot # nextValCount))
            (pconstant emptyEnvironmentRoot)
            t
            0
      )

returnCaseConstr ::
  ZeroPostFn s ->
  ZeroErrorFn s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
returnCaseConstr zp ze focus cont tag valCount valRoot brCount brRoot capEnv t =
  0 #<= valCount
    #&& 0 #<= brCount
    #&& plinkedSequenceRootIsWellFormed # valRoot # valCount
    #&& plinkedSequenceRootIsWellFormed # brRoot # brCount
    #&& focus #== phashConstrValue # tag # valCount # valRoot
    #&& cont #== phashCaseContinuation # brCount # brRoot # capEnv # t
    #&& pif
      (0 #<= tag #&& tag #< brCount)
      (zp (pconstant modeCaseSelect) brRoot valRoot (phashCaseSelectContinuation # capEnv # t # valCount) tag)
      (ze (pconstant errorCaseBranchMissing))

returnCaseInvalid ::
  ZeroErrorFn s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
returnCaseInvalid ze focus cont value brCount brRoot capEnv t =
  pinvert (pvalueIsCaseScrutinee # value)
    #&& 0 #<= brCount
    #&& plinkedSequenceRootIsWellFormed # brRoot # brCount
    #&& focus #== pvalueWitnessHash # value
    #&& cont #== phashCaseContinuation # brCount # brRoot # capEnv # t
    #&& ze (pconstant errorInvalidCaseScrutinee)

-- Exported step verifiers -------------------------------------------------------

-- | Unhoisted body of @verify_return_case_constant@.
verifyReturnCaseConstant ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PBool
verifyReturnCaseConstant pre post scrutinee material brCount brRoot capEnv t =
  pcaseConstantSelection # scrutinee # material # brCount # plam
    ( \root selection ->
        withPreNoAux pre $ \execIdx focus cont cpu mem ->
          focus #== root
            #&& cont #== phashCaseContinuation # brCount # brRoot # capEnv # t
            #&& pconstr selection
              ( \selTag selFs ->
                  pcaseInt
                    selTag
                    [ pats [0, 1, 2] selFs $ \case
                        [tagD, valCntD, valRootD] ->
                          zeroPost
                            post
                            execIdx
                            cpu
                            mem
                            (pconstant modeCaseSelect)
                            brRoot
                            (pasByteStr # valRootD)
                            (phashCaseSelectContinuation # capEnv # t # (pasInt # valCntD))
                            (pasInt # tagD)
                        _ -> perror
                    , zeroErrorPost post execIdx cpu mem (pconstant errorCaseBranchMissing)
                    , zeroErrorPost post execIdx cpu mem (pconstant errorInvalidCaseScrutinee)
                    ]
              )
    )

-- | @verify_return_case_constant(pre, post, scrutinee, material, branches_count, branches_root, captured_environment, tail)@.
pverifyReturnCaseConstant ::
  Term
    s
    ( PData
        :--> PData
        :--> PData
        :--> PData
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PBool
    )
pverifyReturnCaseConstant = phoistAcyclic $ plam verifyReturnCaseConstant

-- | Unhoisted body of @verify_return_step@.
verifyReturnStep :: Term s PData -> Term s PData -> Term s PData -> Term s PBool
verifyReturnStep pre post witness =
  pconstr witness $ \tag fs ->
    pif
      (13 #<= tag #&& tag #<= 27)
      ( withPreNoAux pre $ \execIdx focus cont cpu mem ->
          plet (plam $ \m f e c a -> zeroPost post execIdx cpu mem m f e c a) $ \zpLam ->
            plet (plam $ \r -> zeroErrorPost post execIdx cpu mem r) $ \zeLam ->
              let zp m f e c a = zpLam # m # f # e # c # a
                  ze r = zeLam # r
               in plet (plam $ \a b ce cs t -> applyLambdaBody zp a b ce cs t) $ \lamCoreLam ->
                    plet (plam $ \a bt f nc ra ar t -> applyBuiltinBody zp a bt f nc ra ar t) $ \builtinCoreLam ->
                      let lamCore a b ce cs t = lamCoreLam # a # b # ce # cs # t
                          builtinCore a bt f nc ra ar t = builtinCoreLam # a # bt # f # nc # ra # ar # t
                       in pcaseInt
                            (tag - 13)
                            [ -- 13: ReturnEmptyContinuation { value }
                              returnEmpty zp ze focus cont (pat 0 fs)
                            , -- 14: ReturnApplyArgument { argument, captured_environment, tail }
                              pats [0, 1, 2] fs $ \case
                                [a, e, t] -> returnApplyArgument zp focus cont (pasByteStr # a) (pasByteStr # e) (pasByteStr # t)
                                _ -> perror
                            , -- 15: ReturnApplyLambda { body, closure_environment, closure_summary, tail }
                              pats [0, 1, 2, 3] fs $ \case
                                [b, ce, cs, t] -> returnApplyLambda lamCore focus cont (pasByteStr # b) (pasByteStr # ce) cs (pasByteStr # t)
                                _ -> perror
                            , -- 16: ReturnApplyBuiltin { tag, forces_remaining, arguments_count, arguments_root, tail }
                              pats [0, 1, 2, 3, 4] fs $ \case
                                [bt, f, ac, ar, t] -> returnApplyBuiltin builtinCore focus cont (pasInt # bt) (pasInt # f) (pasInt # ac) (pasByteStr # ar) (pasByteStr # t)
                                _ -> perror
                            , -- 17: ReturnApplyInvalid { function, tail }
                              pats [0, 1] fs $ \case
                                [fn, t] -> returnApplyInvalid ze cont fn (pasByteStr # t)
                                _ -> perror
                            , -- 18: ReturnApplyValueLambda { argument, body, closure_environment, closure_summary, tail }
                              pats [0, 1, 2, 3, 4] fs $ \case
                                [a, b, ce, cs, t] -> returnApplyValueLambda lamCore focus cont (pasByteStr # a) (pasByteStr # b) (pasByteStr # ce) cs (pasByteStr # t)
                                _ -> perror
                            , -- 19: ReturnApplyValueBuiltin { argument, tag, forces_remaining, arguments_count, arguments_root, tail }
                              pats [0, 1, 2, 3, 4, 5] fs $ \case
                                [a, bt, f, ac, ar, t] -> returnApplyValueBuiltin builtinCore focus cont (pasByteStr # a) (pasInt # bt) (pasInt # f) (pasInt # ac) (pasByteStr # ar) (pasByteStr # t)
                                _ -> perror
                            , -- 20: ReturnApplyValueInvalid { argument, function, tail }
                              pats [0, 1, 2] fs $ \case
                                [a, fn, t] -> returnApplyValueInvalid ze focus cont (pasByteStr # a) fn (pasByteStr # t)
                                _ -> perror
                            , -- 21: ReturnForceDelay { body, closure_environment, tail }
                              pats [0, 1, 2] fs $ \case
                                [b, ce, t] -> returnForceDelay zp focus cont (pasByteStr # b) (pasByteStr # ce) (pasByteStr # t)
                                _ -> perror
                            , -- 22: ReturnForceBuiltin { tag, forces_remaining, arguments_count, arguments_root, tail }
                              pats [0, 1, 2, 3, 4] fs $ \case
                                [bt, f, ac, ar, t] -> returnForceBuiltin zp focus cont (pasInt # bt) (pasInt # f) (pasInt # ac) (pasByteStr # ar) (pasByteStr # t)
                                _ -> perror
                            , -- 23: ReturnForceInvalid { value, tail }
                              pats [0, 1] fs $ \case
                                [v, t] -> returnForceInvalid ze focus cont v (pasByteStr # t)
                                _ -> perror
                            , -- 24: ReturnConstrNext { tag, remaining_terms_count, next_term, remaining_terms_tail, values_count, values_root, captured_environment, tail }
                              pats [0, 1, 2, 3, 4, 5, 6, 7] fs $ \case
                                [ct, rc, nt, rt, vc, vr, ce, t] ->
                                  returnConstrNext
                                    zp
                                    focus
                                    cont
                                    (pasInt # ct)
                                    (pasInt # rc)
                                    (pasByteStr # nt)
                                    (pasByteStr # rt)
                                    (pasInt # vc)
                                    (pasByteStr # vr)
                                    (pasByteStr # ce)
                                    (pasByteStr # t)
                                _ -> perror
                            , -- 25: ReturnConstrDone { tag, values_count, values_root, captured_environment, tail }
                              pats [0, 1, 2, 3, 4] fs $ \case
                                [ct, vc, vr, ce, t] ->
                                  returnConstrDone zp focus cont (pasInt # ct) (pasInt # vc) (pasByteStr # vr) (pasByteStr # ce) (pasByteStr # t)
                                _ -> perror
                            , -- 26: ReturnCaseConstr { tag, values_count, values_root, branches_count, branches_root, captured_environment, tail }
                              pats [0, 1, 2, 3, 4, 5, 6] fs $ \case
                                [ct, vc, vr, bc, br, ce, t] ->
                                  returnCaseConstr
                                    zp
                                    ze
                                    focus
                                    cont
                                    (pasInt # ct)
                                    (pasInt # vc)
                                    (pasByteStr # vr)
                                    (pasInt # bc)
                                    (pasByteStr # br)
                                    (pasByteStr # ce)
                                    (pasByteStr # t)
                                _ -> perror
                            , -- 27: ReturnCaseInvalid { value, branches_count, branches_root, captured_environment, tail }
                              pats [0, 1, 2, 3, 4] fs $ \case
                                [v, bc, br, ce, t] ->
                                  returnCaseInvalid ze focus cont v (pasInt # bc) (pasByteStr # br) (pasByteStr # ce) (pasByteStr # t)
                                _ -> perror
                            ]
      )
      (pconstant False)

-- | @verify_return_step(pre, post, witness)@ on tags @13..27@.
pverifyReturnStep :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyReturnStep = phoistAcyclic $ plam verifyReturnStep

-- | Unhoisted body of @verify_case_select_step@.
verifyCaseSelectStep :: Term s PData -> Term s PData -> Term s PData -> Term s PBool
verifyCaseSelectStep pre post witness =
  pconstr witness $ \tag fs ->
    pif
      (tag #== 28)
      ( pats [0, 1, 2, 3, 4, 5] fs $ \case
          [branchD, remBrD, lenD, capEnvD, tailD, valCntD] ->
            plet (pasByteStr # branchD) $ \branch ->
              plet (pasByteStr # remBrD) $ \remBr ->
                plet (pasInt # lenD) $ \len ->
                  plet (pasByteStr # capEnvD) $ \capEnv ->
                    plet (pasByteStr # tailD) $ \t ->
                      plet (pasInt # valCntD) $ \valCnt ->
                        plet (phashCaseSelectContinuation # capEnv # t # valCnt) $ \workRoot ->
                          pats [1, 2, 3, 4, 5, 6, 7] (pconstrFields pre) $ \case
                            [execIdxD, focusD, envD, contD, auxD, cpuD, memD] ->
                              plet (pasInt # auxD) $ \preAux ->
                                plet (pasByteStr # envD) $ \preEnv ->
                                  0 #< len
                                    #&& 0 #<= valCnt
                                    #&& 0 #<= preAux
                                    #&& preAux #< len
                                    #&& plinkedSequenceTailIsWellFormed # remBr # len
                                    #&& plinkedSequenceRootIsWellFormed # preEnv # valCnt
                                    #&& pasByteStr # focusD #== phashSequenceNode # branch # remBr # len
                                    #&& pasByteStr # contD #== workRoot
                                    #&& plet (pasInt # execIdxD)
                                      ( \execIdx ->
                                          plet (pasInt # cpuD) $ \cpu ->
                                            plet (pasInt # memD) $ \mem ->
                                              pif
                                                (0 #< preAux)
                                                (zeroPost post execIdx cpu mem (pconstant modeCaseSelect) remBr preEnv workRoot (preAux - 1))
                                                ( pif
                                                    (valCnt #== 0)
                                                    (zeroPost post execIdx cpu mem (pconstant modeCompute) branch capEnv t 0)
                                                    ( zeroPost
                                                        post
                                                        execIdx
                                                        cpu
                                                        mem
                                                        (pconstant modeCaseApply)
                                                        preEnv
                                                        branch
                                                        (phashCaseApplyContinuation # capEnv # t)
                                                        valCnt
                                                    )
                                                )
                                      )
                            _ -> perror
          _ -> perror
      )
      (pconstant False)

-- | @verify_case_select_step(pre, post, witness)@ on tag @28@ (@SelectCaseBranch@).
pverifyCaseSelectStep :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyCaseSelectStep = phoistAcyclic $ plam verifyCaseSelectStep

-- | Unhoisted body of @verify_case_apply_step@.
verifyCaseApplyStep :: Term s PData -> Term s PData -> Term s PData -> Term s PBool
verifyCaseApplyStep pre post witness =
  pconstr witness $ \tag fs ->
    pif
      (tag #== 29)
      ( pats [0, 1, 2, 3, 4] fs $ \case
          [valD, remValD, lenD, capEnvD, builtD] ->
            plet (pasByteStr # valD) $ \val ->
              plet (pasByteStr # remValD) $ \remVal ->
                plet (pasInt # lenD) $ \len ->
                  plet (pasByteStr # capEnvD) $ \capEnv ->
                    plet (pasByteStr # builtD) $ \builtCont ->
                      plet (phashApplyValueContinuation # val # builtCont) $ \nextCont ->
                        pats [1, 2, 3, 4, 5, 6, 7] (pconstrFields pre) $ \case
                          [execIdxD, focusD, envD, contD, auxD, cpuD, memD] ->
                            0 #< len
                              #&& pasInt # auxD #== len
                              #&& plinkedSequenceTailIsWellFormed # remVal # len
                              #&& pasByteStr # focusD #== phashSequenceNode # val # remVal # len
                              #&& pasByteStr # contD #== phashCaseApplyContinuation # capEnv # builtCont
                              #&& plet (pasInt # execIdxD)
                                ( \execIdx ->
                                    plet (pasByteStr # envD) $ \preEnv ->
                                      plet (pasInt # cpuD) $ \cpu ->
                                        plet (pasInt # memD) $ \mem ->
                                          pif
                                            (len #== 1)
                                            (zeroPost post execIdx cpu mem (pconstant modeCompute) preEnv capEnv nextCont 0)
                                            ( zeroPost
                                                post
                                                execIdx
                                                cpu
                                                mem
                                                (pconstant modeCaseApply)
                                                remVal
                                                preEnv
                                                (phashCaseApplyContinuation # capEnv # nextCont)
                                                (len - 1)
                                            )
                                )
                          _ -> perror
          _ -> perror
      )
      (pconstant False)

-- | @verify_case_apply_step(pre, post, witness)@ on tag @29@ (@ApplyCaseValue@).
pverifyCaseApplyStep :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyCaseApplyStep = phoistAcyclic $ plam verifyCaseApplyStep
