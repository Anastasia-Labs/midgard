{- | Builtin, semantic map-conversion, and top-level core step verifiers of
@onchain/aiken/lib/midgard/cek-machine-v1.ak@ (final slice 2 of 2, K147, lines
1921–2656, completing 100% of @cek-machine-v1.ak@ together with
"Midgard.Lib.Cek.Machine.Core" and "Midgard.Lib.Cek.Machine.Return"):

* builtin step verifiers: @verify_builtin_direct_step@ (:1921),
  @verify_builtin_map_conversion_start_v1@ (:1959),
  @verify_builtin_bls_final_step@ (:2064), @verify_builtin_semantic_step@
  (:2102), @verify_builtin_failure_step@ (:2137),
  @builtin_failure_post_is_exact@ (:2174),
  @verify_builtin_semantic_failure_step@ (:2197),
  @verify_builtin_type_failure_step@ (:2230), @verify_builtin_step@ (:2478);
* semantic map-conversion control step verifiers: @pair_wrapper_is_exact_v1@
  (:2257), @verify_builtin_list_to_map_step_v1@ (:2278),
  @verify_builtin_map_to_list_step_v1@ (:2339),
  @verify_builtin_map_conversion_finish_v1@ (:2400),
  @verify_semantic_builtin_control_step_v1@ (:2422);
* top-level core step and authenticated map-conversion start verifiers:
  @verify_core_step_v1@ (:2517), @verify_authenticated_map_conversion_nodes@
  (:2566).

Every exported function takes values a fraud-proof script read from a redeemer
or datum and keeps every check of its Aiken function on values of the Aiken
types. On @Data@ of another shape, records are read by position.

Key optimisations over Aiken:

* 'pverifyAuthenticatedMapConversionNodes' and 'pverifyBuiltinMapConversionStart'
  decode each semantic constant once through 'psemanticConstantPartsWithCbor',
  match @Data@ and @List<Pair<Data, Data>>@ type CBOR directly as bytes, verify
  top nodes in a single pass with 'ptopNodeMatches', and inline the exact
  constant budgets of @mapData@ (68,246 / 32) and @unMapData@ (24,623 / 32)
  without linking the full PV10 budget table.
* 'pverifyBuiltinBlsFinalStep' uses the exact constant @finalVerify@ budget
  (333,849,714 / 1) without allocating a two-element argument list or linking
  the PV10 budget table.
* 'pverifyBuiltinListToMapStep' and 'pverifyBuiltinMapToListStep' share the
  authenticated pair-wrapper and control-hash update core, comparing @key@,
  @value@ and @pair@ hashes/lengths/memories without allocating intermediate
  @DataSummaryV1@ constructors.
* 'pverifyCoreStep' dispatches on the validated @pre.mode@ in O(1) via
  @pcaseInt@ and checks @post@ field-by-field through 'ppostIs' without
  allocating intermediate @MachineStateV1@ constructors or calling @equalsData@.
-}
module Midgard.Lib.Cek.Machine (
  -- * Semantic map-conversion control step verifier
  pverifySemanticBuiltinControlStep,

  -- * Top-level core step and authenticated map-conversion start
  pverifyCoreStep,
  pverifyAuthenticatedMapConversionNodes,
  pverifyAuthenticatedMapConversionNodesWith,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Cek.Budget (
  pauthenticatedBuiltinFailureBudget,
  pdirectBuiltinBudget,
  ppv11DirectBudget,
  ppv11FailureBudget,
 )
import Midgard.Lib.Cek.Builtin (pargumentsRoot)
import Midgard.Lib.Cek.Builtin.Bls (pverifyDirectBlsFinalRoots)
import Midgard.Lib.Cek.Builtin.Direct (pverifyDirectBuiltin)
import Midgard.Lib.Cek.Builtin.Failure (
  pverifyBlsUncompressFailure,
  pverifyBuiltinTypeFailure,
  pverifyDirectBuiltinFailure,
  pverifyPv11BuiltinFailure,
 )
import Midgard.Lib.Cek.Builtin.Scalar (presultRoot, ptopNodeMatches)
import Midgard.Lib.Cek.Builtin.Semantic (pverifySemanticBuiltin, pverifySemanticBuiltinFailure)
import Midgard.Lib.Cek.Builtin.Semantic.Core (psemanticConstantPartsWithCborWith)
import Midgard.Lib.Cek.Constant (dataType, psemanticConstantRoot)
import Midgard.Lib.Cek.Machine.Core (
  errorBuiltinFailure,
  modeHaltError,
  modeReturn,
  modeSemanticBuiltin,
  pbuiltinArgumentCount,
  phashMapConversionControl,
  plistSequenceFromNode,
  pmapConversionControlIsWellFormed,
  pmapSequenceFromNode,
  ppostIs,
  prootIsHash,
  pverifyComputeStep,
  pverifyLookupStep,
 )
import Midgard.Lib.Cek.Machine.Return (
  verifyCaseApplyStep,
  verifyCaseSelectStep,
  verifyReturnCaseConstant,
  verifyReturnStep,
 )
import Midgard.Lib.Cek.Proof (phashBuiltinValue)
import Midgard.Lib.Cek.Proof.Machine (
  emptyContinuationRoot,
  emptyEnvironmentRoot,
  errorTermRoot,
 )
import Midgard.Lib.CekData (
  pdataNodeCborLength,
  pdataNodeMemory,
  phashDataListNode,
  phashDataNode,
  phashDataPairNode,
  pverifyDataListLink,
  pverifyDataNode,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants ---------------------------------------------------------------------

-- | Canonical type CBOR of @List<Pair<Data, Data>>@ (@9f 05 06 08 08 ff@).
dataPairListType :: ByteString
dataPairListType = "\x9f\x05\x06\x08\x08\xff"

uint32Max, uint64Max :: Integer
uint32Max = 4294967295
uint64Max = 18446744073709551615

pnone :: Term s PData
pnone = pconstant (PD.Constr 1 [])

psome :: Term s PData -> Term s PData
psome x = pconstrOf 0 [x]

-- Post-state helpers ------------------------------------------------------------

type ReturnPostFn s = Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PBool
type BuiltinErrorPostFn s = Term s PInteger -> Term s PInteger -> Term s PBool

-- | Match @post == exact_state(pre, mode_return, result_root, empty_env, pre.cont, 0, cpuDelta, memDelta)@.
returnPost :: Term s PData -> Term s PData -> Term s PByteString -> Term s PInteger -> Term s PInteger -> Term s PBool
returnPost pre post resultRoot cpuDelta memDelta =
  pats [1, 4, 6, 7] (pconstrFields pre) $ \case
    [execIdxD, contD, cpuD, memD] ->
      ppostIs
        # post
        # pconstant modeReturn
        # (pasInt # execIdxD)
        # resultRoot
        # pconstant emptyEnvironmentRoot
        # (pasByteStr # contD)
        # 0
        # (pasInt # cpuD + cpuDelta)
        # (pasInt # memD + memDelta)
    _ -> perror

-- | Match @post == exact_state(pre, mode_halt_error, errorTermRoot, empty_env, empty_cont, error_builtin_failure, cpuDelta, memDelta)@.
builtinErrorPost :: Term s PData -> Term s PData -> Term s PInteger -> Term s PInteger -> Term s PBool
builtinErrorPost pre post cpuDelta memDelta =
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

-- | Match @post == exact_state(pre, mode_semantic_builtin, focusRoot, empty_env, pre.cont, 0, 0, 0)@.
semanticStartPost :: Term s PData -> Term s PData -> Term s PByteString -> Term s PBool
semanticStartPost pre post controlHash =
  pats [1, 4, 6, 7] (pconstrFields pre) $ \case
    [execIdxD, contD, cpuD, memD] ->
      ppostIs
        # post
        # pconstant modeSemanticBuiltin
        # (pasInt # execIdxD)
        # controlHash
        # pconstant emptyEnvironmentRoot
        # (pasByteStr # contD)
        # 0
        # (pasInt # cpuD)
        # (pasInt # memD)
    _ -> perror

-- Map-conversion start shared core ----------------------------------------------

{- | Validates @tag in {38, 43}@, semantic constant types, top nodes, memory
equations, and matching sequence lengths, and computes the hashed
@MapConversionControlV1@ root.
-}
mapConversionStartControlHash ::
  Bool ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString
mapConversionStartControlHash compactedOnly tag source result material budgetCpu budgetMem =
  pguard (tag #== 38 #|| tag #== 43) $
    pats [0, 1, 2, 3, 4, 5] (pconstrFields material) $ \case
      [srcNode, srcList, srcPairs, resNode, resList, resPairs] ->
        psemanticConstantPartsWithCborWith compactedOnly # source # plam
          ( \srcTypeCbor _ srcPayload srcMem ->
              psemanticConstantPartsWithCborWith compactedOnly # result # plam
                ( \resTypeCbor _ resPayload resMem ->
                    pguard
                      ( ptopNodeMatches # srcPayload # srcNode # srcList # srcPairs
                          #&& ptopNodeMatches # resPayload # resNode # resList # resPairs
                      )
                      $ let resRoot =
                              if compactedOnly
                                then psemanticConstantRoot # resTypeCbor # resPayload # resMem
                                else presultRoot # result
                            finish srcSeq dstSeq =
                              pats [0, 1, 2, 3] (pconstrFields srcSeq) $ \case
                                [srcRootD, srcLenD, srcCborD, srcMemD] ->
                                  pats [0, 1, 2, 3] (pconstrFields dstSeq) $ \case
                                    [dstRootD, dstLenD, dstCborD, dstMemD] ->
                                      plet (pasInt # srcLenD) $ \srcLen ->
                                        plet (pasInt # dstLenD) $ \dstLen ->
                                          plet (pasInt # srcMemD) $ \srcSeqMem ->
                                            plet (pasInt # dstMemD) $ \dstSeqMem ->
                                              pguard
                                                ( srcLen #== dstLen
                                                    #&& pif
                                                      (tag #== 38)
                                                      ( srcTypeCbor #== pconstant dataPairListType
                                                          #&& resTypeCbor #== pconstant dataType
                                                          #&& srcMem #== srcSeqMem - srcLen * 4
                                                          #&& resMem #== dstSeqMem + 4
                                                      )
                                                      ( srcTypeCbor #== pconstant dataType
                                                          #&& resTypeCbor #== pconstant dataPairListType
                                                          #&& srcMem #== srcSeqMem + 4
                                                          #&& resMem #== dstSeqMem - dstLen * 4
                                                      )
                                                )
                                                $ phashMapConversionControl
                                                # pconstrOf
                                                  0
                                                  [ pI tag
                                                  , pB resRoot
                                                  , srcRootD
                                                  , srcLenD
                                                  , srcCborD
                                                  , srcMemD
                                                  , dstRootD
                                                  , dstLenD
                                                  , dstCborD
                                                  , dstMemD
                                                  , pI budgetCpu
                                                  , pI budgetMem
                                                  ]
                                    _ -> perror
                                _ -> perror
                         in pif
                              (tag #== 38)
                              (finish (plistSequenceFromNode # srcNode) (pmapSequenceFromNode # resNode))
                              (finish (pmapSequenceFromNode # srcNode) (plistSequenceFromNode # resNode))
                )
          )
      _ -> perror

-- Builtin step verifiers --------------------------------------------------------

verifyBuiltinDirectStepWith :: ReturnPostFn s -> Term s PData -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Term s PBool
verifyBuiltinDirectStepWith rp pre tag arguments result =
  pargumentsRoot # arguments # plam
    ( \argsRoot argsCount ->
        let check budgetCpu budgetMem =
              argsCount #== pbuiltinArgumentCount # tag
                #&& pasByteStr # pat 2 (pconstrFields pre) #== phashBuiltinValue # tag # 0 # argsCount # argsRoot
                #&& pverifyDirectBuiltin # tag # arguments # result
                #&& rp (presultRoot # result) budgetCpu budgetMem
         in pif
              (86 #< tag)
              (ppv11DirectBudget # tag # arguments # plam check)
              (pdirectBuiltinBudget # tag # arguments # plam check)
    )

verifyBuiltinMapConversionStart :: Term s PData -> Term s PData -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Term s PData -> Term s PBool
verifyBuiltinMapConversionStart pre post tag arguments result material =
  pnonEmpty arguments $ \source rest ->
    pnoMore rest $
      pguard (tag #== 38 #|| tag #== 43) $
        pargumentsRoot # arguments # plam
          ( \argsRoot argsCount ->
              plet
                ( mapConversionStartControlHash
                    False
                    tag
                    source
                    result
                    material
                    (pif (tag #== 38) 68246 24623)
                    32
                )
                $ \controlHash ->
                  pif
                    (argsCount #== 1)
                    ( pasByteStr # pat 2 (pconstrFields pre) #== phashBuiltinValue # tag # 0 # argsCount # argsRoot
                        #&& semanticStartPost pre post controlHash
                    )
                    (pconstant False)
          )

verifyBuiltinBlsFinalStepWith :: ReturnPostFn s -> Term s PData -> Term s PByteString -> Term s PByteString -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
verifyBuiltinBlsFinalStepWith rp pre leftRoot rightRoot left right result =
  pverifyDirectBlsFinalRoots # (pasByteStr # pat 2 (pconstrFields pre)) # leftRoot # rightRoot # left # right # result
    #&& rp (presultRoot # result) 333849714 1

verifyBuiltinSemanticStepWith :: ReturnPostFn s -> Term s PData -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Term s PData -> Term s PBool
verifyBuiltinSemanticStepWith rp pre tag arguments result material =
  pargumentsRoot # arguments # plam
    ( \argsRoot argsCount ->
        pdirectBuiltinBudget # tag # arguments # plam
          ( \budgetCpu budgetMem ->
              argsCount #== pbuiltinArgumentCount # tag
                #&& pasByteStr # pat 2 (pconstrFields pre) #== phashBuiltinValue # tag # 0 # argsCount # argsRoot
                #&& pverifySemanticBuiltin # tag # arguments # result # material
                #&& rp (presultRoot # result) budgetCpu budgetMem
          )
    )

builtinFailurePostIsExactWith :: BuiltinErrorPostFn s -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PBool
builtinFailurePostIsExactWith ep tag arguments =
  pif
    (86 #< tag)
    (ppv11FailureBudget # tag # arguments # plam ep)
    (pauthenticatedBuiltinFailureBudget # tag # arguments # plam ep)

verifyBuiltinFailureStepWith :: BuiltinErrorPostFn s -> Term s PData -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PBool
verifyBuiltinFailureStepWith ep pre tag arguments =
  plet (pasByteStr # pat 2 (pconstrFields pre)) $ \preFocus ->
    pif
      (tag #== 59 #|| tag #== 66)
      (pverifyBlsUncompressFailure # tag # preFocus # arguments)
      ( pif
          (86 #< tag)
          (pverifyPv11BuiltinFailure # tag # preFocus # arguments)
          (pverifyDirectBuiltinFailure # tag # preFocus # arguments)
      )
      #&& builtinFailurePostIsExactWith ep tag arguments

verifyBuiltinSemanticFailureStepWith :: BuiltinErrorPostFn s -> Term s PData -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData -> Term s PBool
verifyBuiltinSemanticFailureStepWith ep pre tag arguments material =
  pargumentsRoot # arguments # plam
    ( \argsRoot argsCount ->
        argsCount #== pbuiltinArgumentCount # tag
          #&& pasByteStr # pat 2 (pconstrFields pre) #== phashBuiltinValue # tag # 0 # argsCount # argsRoot
          #&& pverifySemanticBuiltinFailure # tag # arguments # material
          #&& ep 0 0
    )

verifyBuiltinTypeFailureStepWith :: BuiltinErrorPostFn s -> Term s PData -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PBool
verifyBuiltinTypeFailureStepWith ep pre tag arguments =
  pverifyBuiltinTypeFailure # tag # (pasByteStr # pat 2 (pconstrFields pre)) # arguments
    #&& ep 0 0

verifyBuiltinStep :: Term s PData -> Term s PData -> Term s PData -> Term s PBool
verifyBuiltinStep pre post witness =
  pconstr witness $ \tag fs ->
    pif
      (30 #<= tag #&& tag #<= 39)
      ( plet (plam $ \r cp mm -> returnPost pre post r cp mm) $ \rpLam ->
          plet (plam $ \cp mm -> builtinErrorPost pre post cp mm) $ \epLam ->
            let rp r cp mm = rpLam # r # cp # mm
                ep cp mm = epLam # cp # mm
             in pcaseInt
                  (tag - 30)
                  [ -- 30: ExecuteBuiltinDirect { tag, arguments, result }
                    pats [0, 1, 2] fs $ \case
                      [bt, args, res] -> verifyBuiltinDirectStepWith rp pre (pasInt # bt) (pasList # args) res
                      _ -> perror
                  , -- 31: ExecuteBuiltinSemantic { tag, arguments, result, material }
                    pats [0, 1, 2, 3] fs $ \case
                      [bt, args, res, mat] -> verifyBuiltinSemanticStepWith rp pre (pasInt # bt) (pasList # args) res mat
                      _ -> perror
                  , -- 32: StartBuiltinMapConversion { tag, arguments, result, material }
                    pats [0, 1, 2, 3] fs $ \case
                      [bt, args, res, mat] -> verifyBuiltinMapConversionStart pre post (pasInt # bt) (pasList # args) res mat
                      _ -> perror
                  , pconstant False -- 33: StepBuiltinListToMap (mode_semantic_builtin)
                  , pconstant False -- 34: StepBuiltinMapToList (mode_semantic_builtin)
                  , pconstant False -- 35: FinishBuiltinMapConversion (mode_semantic_builtin)
                  , -- 36: ExecuteBuiltinSemanticFailure { tag, arguments, material }
                    pats [0, 1, 2] fs $ \case
                      [bt, args, mat] -> verifyBuiltinSemanticFailureStepWith ep pre (pasInt # bt) (pasList # args) mat
                      _ -> perror
                  , -- 37: ExecuteBuiltinBlsFinal { left_root, right_root, left, right, result }
                    pats [0, 1, 2, 3, 4] fs $ \case
                      [lr, rr, l, r, res] -> verifyBuiltinBlsFinalStepWith rp pre (pasByteStr # lr) (pasByteStr # rr) l r res
                      _ -> perror
                  , -- 38: ExecuteBuiltinFailure { tag, arguments }
                    pats [0, 1] fs $ \case
                      [bt, args] -> verifyBuiltinFailureStepWith ep pre (pasInt # bt) (pasList # args)
                      _ -> perror
                  , -- 39: ExecuteBuiltinTypeFailure { tag, arguments }
                    pats [0, 1] fs $ \case
                      [bt, args] -> verifyBuiltinTypeFailureStepWith ep pre (pasInt # bt) (pasList # args)
                      _ -> perror
                  ]
      )
      (pconstant False)

-- Semantic map-conversion control step verifiers --------------------------------

pairWrapperIsExact :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pairWrapperIsExact pairNode firstNode secondNode keyNode valNode =
  pverifyDataNode # pairNode # psome firstNode # pnone
    #&& pconstr pairNode
      ( \pt pfs ->
          pt #== 0 #&& pats [0, 1] pfs (\case [cD, cntD] -> pasInt # cD #== 0 #&& pasInt # cntD #== 2; _ -> perror)
      )
    #&& pverifyDataListLink # firstNode # keyNode # psome secondNode
    #&& pverifyDataListLink # secondNode # valNode # pnone

{- | Shared step verifier for @StepBuiltinListToMap@ (@isListToMap = True@,
tag 38) and @StepBuiltinMapToList@ (@isListToMap = False@, tag 43).
-}
mapConversionStepCore ::
  Term s PBool ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
mapConversionStepCore isListToMap pre post control listNode pairNode pair first second key val =
  pats [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11] (pconstrFields control) $ \case
    [tagD, resD, srcD, srcRemD, srcLenD, srcMemD, dstD, dstRemD, dstLenD, dstMemD, cpuD, memD] ->
      plet (pasInt # tagD) $ \tag ->
        plet (pasInt # srcRemD) $ \srcRem ->
          pguard (tag #== pif isListToMap 38 43 #&& 0 #< srcRem) $
            plet (phashDataNode # key) $ \keyRoot ->
              plet (pdataNodeCborLength # key) $ \keyLen ->
                plet (pdataNodeMemory # key) $ \keyMem ->
                  plet (phashDataNode # val) $ \valRoot ->
                    plet (pdataNodeCborLength # val) $ \valLen ->
                      plet (pdataNodeMemory # val) $ \valMem ->
                        plet (phashDataNode # pair) $ \pairRoot ->
                          plet (pdataNodeCborLength # pair) $ \pairLen ->
                            plet (pdataNodeMemory # pair) $ \pairMem ->
                              pats [0, 1, 2, 3, 4, 5, 6] (pconstrFields listNode) $ \case
                                [lHeadD, lHeadLenD, lHeadMemD, lTailD, lLenD, lPayloadD, lMemD] ->
                                  pats [0, 1, 2, 3, 4, 5, 6, 7, 8, 9] (pconstrFields pairNode) $ \case
                                    [pKeyD, pKeyLenD, pKeyMemD, pValD, pValLenD, pValMemD, pTailD, pLenD, pPayloadD, pMemD] ->
                                      plet (pasInt # lHeadLenD) $ \lHeadLen ->
                                        plet (pasInt # lHeadMemD) $ \lHeadMem ->
                                          plet (pasInt # pKeyLenD) $ \pKeyLen ->
                                            plet (pasInt # pKeyMemD) $ \pKeyMem ->
                                              plet (pasInt # pValLenD) $ \pValLen ->
                                                plet (pasInt # pValMemD) $ \pValMem ->
                                                  plet (pasInt # srcLenD) $ \srcLen ->
                                                    plet (pasInt # srcMemD) $ \srcMem ->
                                                      plet (pasInt # dstRemD) $ \dstRem ->
                                                        plet (pasInt # dstLenD) $ \dstLen ->
                                                          plet (pasInt # dstMemD) $ \dstMem ->
                                                            let listMatches r rem' plen' mem' =
                                                                  phashDataListNode # listNode #== r
                                                                    #&& pasInt # lLenD #== rem'
                                                                    #&& pasInt # lPayloadD #== plen'
                                                                    #&& pasInt # lMemD #== mem'
                                                                    #&& pasByteStr # lHeadD #== pairRoot
                                                                    #&& lHeadLen #== pairLen
                                                                    #&& lHeadMem #== pairMem
                                                                pairMatches r rem' plen' mem' =
                                                                  phashDataPairNode # pairNode #== r
                                                                    #&& pasInt # pLenD #== rem'
                                                                    #&& pasInt # pPayloadD #== plen'
                                                                    #&& pasInt # pMemD #== mem'
                                                                    #&& pasByteStr # pKeyD #== keyRoot
                                                                    #&& pKeyLen #== keyLen
                                                                    #&& pKeyMem #== keyMem
                                                                    #&& pasByteStr # pValD #== valRoot
                                                                    #&& pValLen #== valLen
                                                                    #&& pValMem #== valMem
                                                                pairCborDelta = pKeyLen + pValLen
                                                                pairMemDelta = pKeyMem + pValMem
                                                             in pats [1, 2, 3, 4, 6, 7] (pconstrFields pre) $ \case
                                                                  [execIdxD, focusD, envD, contD, pCpuD, pMemD] ->
                                                                    pasByteStr # focusD #== phashMapConversionControl # control
                                                                      #&& pif
                                                                        isListToMap
                                                                        ( listMatches (pasByteStr # srcD) srcRem srcLen srcMem
                                                                            #&& pairWrapperIsExact pair first second key val
                                                                            #&& pairMatches (pasByteStr # dstD) dstRem dstLen dstMem
                                                                        )
                                                                        ( pairMatches (pasByteStr # srcD) srcRem srcLen srcMem
                                                                            #&& pairWrapperIsExact pair first second key val
                                                                            #&& listMatches (pasByteStr # dstD) dstRem dstLen dstMem
                                                                        )
                                                                      #&& plet
                                                                        ( pif
                                                                            isListToMap
                                                                            ( pconstrOf
                                                                                0
                                                                                [ tagD
                                                                                , resD
                                                                                , lTailD
                                                                                , pI (srcRem - 1)
                                                                                , pI (srcLen - lHeadLen)
                                                                                , pI (srcMem - lHeadMem)
                                                                                , pTailD
                                                                                , pI (dstRem - 1)
                                                                                , pI (dstLen - pairCborDelta)
                                                                                , pI (dstMem - pairMemDelta)
                                                                                , cpuD
                                                                                , memD
                                                                                ]
                                                                            )
                                                                            ( pconstrOf
                                                                                0
                                                                                [ tagD
                                                                                , resD
                                                                                , pTailD
                                                                                , pI (srcRem - 1)
                                                                                , pI (srcLen - pairCborDelta)
                                                                                , pI (srcMem - pairMemDelta)
                                                                                , lTailD
                                                                                , pI (dstRem - 1)
                                                                                , pI (dstLen - lHeadLen)
                                                                                , pI (dstMem - lHeadMem)
                                                                                , cpuD
                                                                                , memD
                                                                                ]
                                                                            )
                                                                        )
                                                                        ( \nextControl ->
                                                                            ppostIs
                                                                              # post
                                                                              # pconstant modeSemanticBuiltin
                                                                              # (pasInt # execIdxD)
                                                                              # (phashMapConversionControl # nextControl)
                                                                              # (pasByteStr # envD)
                                                                              # (pasByteStr # contD)
                                                                              # 0
                                                                              # (pasInt # pCpuD)
                                                                              # (pasInt # pMemD)
                                                                        )
                                                                  _ -> perror
                                    _ -> perror
                                _ -> perror
    _ -> perror

verifyBuiltinMapConversionFinish :: Term s PData -> Term s PData -> Term s PData -> Term s PBool
verifyBuiltinMapConversionFinish pre post control =
  pmapConversionControlIsWellFormed # control
    #&& pats [1, 3, 10, 11] (pconstrFields control)
      ( \case
          [resD, srcRemD, cpuD, memD] ->
            pasInt # srcRemD #== 0
              #&& pasByteStr # pat 2 (pconstrFields pre) #== phashMapConversionControl # control
              #&& returnPost pre post (pasByteStr # resD) (pasInt # cpuD) (pasInt # memD)
          _ -> perror
      )

verifySemanticBuiltinControlStep :: Term s PData -> Term s PData -> Term s PData -> Term s PBool
verifySemanticBuiltinControlStep pre post witness =
  pconstr witness $ \tag fs ->
    pif
      (33 #<= tag #&& tag #<= 35)
      ( plet (plam $ \isL2M ctrl ln pn p f1 f2 k v -> mapConversionStepCore isL2M pre post ctrl ln pn p f1 f2 k v) $ \stepCore ->
          pcaseInt
            (tag - 33)
            [ -- 33: StepBuiltinListToMap { control, source, pair, first, second, key, value, destination }
              pats [0, 1, 2, 3, 4, 5, 6, 7] fs $ \case
                [ctrl, src, pair, f1, f2, k, v, dst] ->
                  stepCore # pconstant True # ctrl # src # dst # pair # f1 # f2 # k # v
                _ -> perror
            , -- 34: StepBuiltinMapToList { control, source, destination, pair, first, second, key, value }
              pats [0, 1, 2, 3, 4, 5, 6, 7] fs $ \case
                [ctrl, src, dst, pair, f1, f2, k, v] ->
                  stepCore # pconstant False # ctrl # dst # src # pair # f1 # f2 # k # v
                _ -> perror
            , -- 35: FinishBuiltinMapConversion { control }
              verifyBuiltinMapConversionFinish pre post (pat 0 fs)
            ]
      )
      (pconstant False)

-- | @verify_semantic_builtin_control_step_v1(pre, post, witness)@ on tags @33..35@.
pverifySemanticBuiltinControlStep :: Term s (PData :--> PData :--> PData :--> PBool)
pverifySemanticBuiltinControlStep = phoistAcyclic $ plam verifySemanticBuiltinControlStep

-- Top-level core step and authenticated map-conversion start --------------------

-- | @verify_core_step_v1(pre, post, witness)@.
pverifyCoreStep :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyCoreStep = phoistAcyclic $ plam $ \pre post witness ->
  pnonEmpty (pconstrFields pre) $ \preModeD preRest ->
    plet (pasInt # preModeD) $ \preMode ->
      preMode #<= 8
        #&& 0 #<= preMode
        #&& plet
          ( plam $ \restFs k ->
              pats [0, 1, 2, 3, 4, 5, 6] restFs $ \case
                [execD, focusD, envD, contD, auxD, cpuD, memD] ->
                  plet (pasInt # execD) $ \execIdx ->
                    plet (pasInt # auxD) $ \aux ->
                      plet (pasInt # cpuD) $ \cpu ->
                        plet (pasInt # memD) $ \mem ->
                          0 #<= execIdx
                            #&& execIdx #<= pconstant uint32Max
                            #&& prootIsHash # (pasByteStr # focusD)
                            #&& prootIsHash # (pasByteStr # envD)
                            #&& prootIsHash # (pasByteStr # contD)
                            #&& 0 #<= aux
                            #&& aux #<= pconstant uint64Max
                            #&& 0 #<= cpu
                            #&& cpu #<= pconstant uint64Max
                            #&& 0 #<= mem
                            #&& mem #<= pconstant uint64Max
                            #&& k # execIdx
                _ -> perror
          )
          ( \checkRest ->
              checkRest # preRest # plam
                ( \preExecIdx ->
                    pnonEmpty (pconstrFields post) $ \postModeD postRest ->
                      plet (pasInt # postModeD) $ \postMode ->
                        postMode #<= 8
                          #&& 0 #<= postMode
                          #&& checkRest # postRest # plam
                            ( \postExecIdx ->
                                preExecIdx #== postExecIdx
                                  #&& pcaseInt
                                    preMode
                                    [ pverifyComputeStep # pre # post # witness -- 0: mode_compute
                                    , pconstr witness $ \wtag wfs -> -- 1: mode_return
                                        pif
                                          (wtag #== 41)
                                          ( pats [0, 1, 2, 3, 4, 5] wfs $ \case
                                              [scrut, mat, bc, br, ce, t] ->
                                                verifyReturnCaseConstant pre post scrut mat (pasInt # bc) (pasByteStr # br) (pasByteStr # ce) (pasByteStr # t)
                                              _ -> perror
                                          )
                                          (verifyReturnStep pre post witness)
                                    , pverifyLookupStep # pre # post # witness -- 2: mode_lookup
                                    , verifyBuiltinStep pre post witness -- 3: mode_builtin
                                    , pconstant False -- 4: mode_halt_success
                                    , pconstant False -- 5: mode_halt_error
                                    , verifyCaseSelectStep pre post witness -- 6: mode_case_select
                                    , verifyCaseApplyStep pre post witness -- 7: mode_case_apply
                                    , verifySemanticBuiltinControlStep pre post witness -- 8: mode_semantic_builtin
                                    ]
                            )
                )
          )

-- | @verify_authenticated_map_conversion_nodes(pre, post, tag, arguments, result, material, budget)@
-- parameterized by @compactedOnly@ (@True@ drops inline @ConstantValue@ decoding).
pverifyAuthenticatedMapConversionNodesWith ::
  Bool ->
  Term s (PData :--> PData :--> PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PData :--> PBool)
pverifyAuthenticatedMapConversionNodesWith compactedOnly = phoistAcyclic $ plam $ \pre post tag arguments result material budget ->
  pnonEmpty arguments $ \source rest ->
    pnoMore rest $
      pats [0, 1] (pconstrFields budget) $ \case
        [cpuD, memD] ->
          plet (mapConversionStartControlHash compactedOnly tag source result material (pasInt # cpuD) (pasInt # memD)) $ \controlHash ->
            semanticStartPost pre post controlHash
        _ -> perror

-- | @verify_authenticated_map_conversion_nodes(pre, post, tag, arguments, result, material, budget)@.
pverifyAuthenticatedMapConversionNodes ::
  Term s (PData :--> PData :--> PInteger :--> PBuiltinList PData :--> PData :--> PData :--> PData :--> PBool)
pverifyAuthenticatedMapConversionNodes = pverifyAuthenticatedMapConversionNodesWith False
