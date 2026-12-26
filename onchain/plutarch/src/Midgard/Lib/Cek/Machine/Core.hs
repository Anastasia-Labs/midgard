{- | First slice (K146, slice 1 of 2) of the CEK machine core in
@onchain/aiken/lib/midgard/cek-machine-v1.ak@ (lines 1–1023):

* constants: @mode_*@ (@0..8@), @error_*@ (@0..8@), @unit_type_root@,
  @startup_cpu@, @startup_memory@, @machine_step_cpu@, @machine_step_memory@,
  @map_conversion_control_domain@;
* machine-state construction, validation and hashing: @initial_state_v1@,
  @state_is_well_formed@, @hash_state_v1@, @exact_state@,
  @exact_compute_successor@, @error_successor@;
* builtin force and argument arity lookups: @builtin_force_count@ (O(1) 101-byte
  table via 'pbyteAt'), @builtin_argument_count@ (re-exported from
  "Midgard.Lib.Cek.Budget");
* value, sequence and environment witness helpers: @value_witness_hash@,
  @value_is_lambda_or_builtin@, @value_is_delay_or_forceable_builtin@,
  @value_is_case_scrutinee@, @linked_sequence_tail_is_well_formed@,
  @linked_sequence_root_is_well_formed@, @environment_summary_matches@,
  @environment_summary_length@;
* map-conversion control encoding, validation, hashing and node-to-sequence
  adapters: @encode_map_conversion_control_v1@,
  @map_conversion_control_is_well_formed_v1@, @hash_map_conversion_control_v1@,
  @data_summary_from_node_v1@ (re-exported from "Midgard.Lib.Cek.Builtin.Scalar"),
  @list_sequence_from_node_v1@ (re-exported from
  "Midgard.Lib.Cek.Builtin.Semantic.Core"), @map_sequence_from_node_v1@;
* step verifiers: @verify_compute_step@ (tags @0..10@ and @40@
  @ComputeContextConstant@), @verify_lookup_step@ (tags @11..12@).

Every exported function takes values a fraud-proof script read from a redeemer
or datum and keeps every check of its Aiken function on values of the Aiken
types. On @Data@ of another shape, records are read by position.

'phashState' validates and hashes the 8 state fields in a single unpack without
calling 'pstateIsWellFormed' separately. 'pverifyComputeStep' and
'pverifyLookupStep' compare @post@ field-by-field through 'ppostIs' without
allocating an intermediate @MachineStateV1@ constructor or calling @equalsData@.
'pencodeMapConversionControl' and 'phashMapConversionControl' serialise the
record's integer @Data@ fields directly with @serialiseData@ without unpacking
and re-boxing them, matching @cbor.serialise@ on all integers (negative,
@uint64@ and multi-word) while cutting both script size and memory.

Where this slice (K146, together with "Midgard.Lib.Cek.Proof.Machine") ends and
K147 (final slice 2 of 2 of @cek-machine-v1.ak@) starts:

* @cek-proof-v1.ak@: COMPLETE (all 32 live @pub fn@s ported across K141, K142
  and K146).
* @cek-machine-v1.ak@ lines 1–1023: COMPLETE.
* Exact remaining functions in @cek-machine-v1.ak@ for K147 (lines 1024–2656):
  @verify_return_empty@ (:1024), @verify_return_apply_argument@ (:1047),
  @verify_return_apply_lambda@ (:1067), @verify_return_apply_builtin@ (:1095),
  @verify_return_apply_invalid@ (:1149), @verify_return_apply_value_lambda@
  (:1170), @verify_return_apply_value_builtin@ (:1204),
  @verify_return_apply_value_invalid@ (:1259), @verify_return_force_delay@
  (:1282), @verify_return_force_builtin@ (:1300), @verify_return_force_invalid@
  (:1341), @verify_return_constr_next@ (:1356), @verify_return_constr_done@
  (:1401), @verify_return_case_constr@ (:1438), @verify_return_case_invalid@
  (:1474), @verify_return_case_constant@ (:1502), @verify_return_step@ (:1542),
  @verify_case_select_step@ (:1788), @verify_case_apply_step@ (:1874),
  @verify_builtin_direct_step@ (:1948), @verify_builtin_semantic_step@ (:1994),
  @verify_builtin_start_map_conversion@ (:2040),
  @verify_builtin_semantic_failure_step@ (:2169),
  @verify_builtin_bls_final_step@ (:2202), @verify_builtin_failure_step@
  (:2254), @verify_builtin_type_failure_step@ (:2300), @verify_builtin_step@
  (:2340), @verify_semantic_builtin_control_step_v1@ (:2410),
  @verify_core_step_v1@ (:2548), @verify_authenticated_map_conversion_nodes@
  (:2574).
-}
module Midgard.Lib.Cek.Machine.Core (
  -- * Constants
  modeCompute,
  modeReturn,
  modeLookup,
  modeBuiltin,
  modeHaltSuccess,
  modeHaltError,
  modeCaseSelect,
  modeCaseApply,
  modeSemanticBuiltin,
  errorExplicit,
  errorUnboundVariable,
  errorInvalidApplication,
  errorInvalidForce,
  errorNonconstantHalt,
  errorInvalidCaseScrutinee,
  errorCaseBranchMissing,
  errorBuiltinFailure,
  errorNonUnitHalt,
  unitTypeRoot,
  startupCpu,
  startupMemory,
  machineStepCpu,
  machineStepMemory,
  mapConversionControlDomain,

  -- * Machine state
  pwithState,
  ppostIs,
  pinitialState,
  prootIsHash,
  pstateIsWellFormed,
  phashState,
  pexactState,
  pexactComputeSuccessor,
  perrorSuccessor,

  -- * Builtin arities
  pbuiltinForceCount,
  pbuiltinArgumentCount,

  -- * Value, sequence and environment helpers
  pvalueWitnessHash,
  pvalueIsLambdaOrBuiltin,
  pvalueIsDelayOrForceableBuiltin,
  pvalueIsCaseScrutinee,
  plinkedSequenceTailIsWellFormed,
  plinkedSequenceRootIsWellFormed,
  penvironmentSummaryMatches,
  penvironmentSummaryLength,

  -- * Map conversion control and node adapters
  pencodeMapConversionControl,
  pmapConversionControlIsWellFormed,
  phashMapConversionControl,
  plistSequenceFromNode,
  pmapSequenceFromNode,

  -- * Compute and lookup step verifiers
  pverifyComputeStep,
  pverifyLookupStep,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.Cek.Budget (pbuiltinArgumentCount)
import Midgard.Lib.Cek.Builtin.Semantic.Core (pdataSequenceFromListNode)
import Midgard.Lib.Cek.Proof (
  emptySequenceRoot,
  phashBlsMillerLoopValue,
  phashBuiltinValue,
  phashConstantValue,
  phashConstrValue,
  phashDelayValue,
  phashLambdaValue,
 )
import Midgard.Lib.Cek.Proof.Machine (
  emptyContinuationRoot,
  emptyEnvironmentRoot,
  errorTermRoot,
  phashApplicationTerm,
  phashApplyArgumentContinuation,
  phashBuiltinTerm,
  phashCaseContinuation,
  phashCaseTerm,
  phashConstantTerm,
  phashConstrContinuation,
  phashConstrTerm,
  phashContextConstantTerm,
  phashDelayTerm,
  phashEnvironmentNode,
  phashForceContinuation,
  phashForceTerm,
  phashLambdaTerm,
  phashMachineState,
  phashSequenceNode,
  phashVariableTerm,
 )
import Midgard.Lib.CekData (emptyDataListRoot, emptyDataPairRoot)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pguard,
  pinvert,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesHead)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- Constants ---------------------------------------------------------------------

modeCompute, modeReturn, modeLookup, modeBuiltin, modeHaltSuccess, modeHaltError, modeCaseSelect, modeCaseApply, modeSemanticBuiltin :: Integer
modeCompute = 0
modeReturn = 1
modeLookup = 2
modeBuiltin = 3
modeHaltSuccess = 4
modeHaltError = 5
modeCaseSelect = 6
modeCaseApply = 7
modeSemanticBuiltin = 8

errorExplicit, errorUnboundVariable, errorInvalidApplication, errorInvalidForce, errorNonconstantHalt, errorInvalidCaseScrutinee, errorCaseBranchMissing, errorBuiltinFailure, errorNonUnitHalt :: Integer
errorExplicit = 0
errorUnboundVariable = 1
errorInvalidApplication = 2
errorInvalidForce = 3
errorNonconstantHalt = 4
errorInvalidCaseScrutinee = 5
errorCaseBranchMissing = 6
errorBuiltinFailure = 7
errorNonUnitHalt = 8

-- | @hash_blob_chunk_v1(#"9f03ff")@: the root of the canonical unit type CBOR.
unitTypeRoot :: ByteString
unitTypeRoot =
  "\xc0\x7f\xe5\x71\x3d\x1b\x85\xf6\x63\x40\x1f\x9f\x90\x7b\x3e\x1d\x21\x12\x6b\x9a\x78\xc5\xa6\x47\x48\x39\xf7\xdc\x98\x41\xf3\xd6"

startupCpu, startupMemory, machineStepCpu, machineStepMemory :: Integer
startupCpu = 100
startupMemory = 100
machineStepCpu = 16000
machineStepMemory = 100

uint32Max, uint64Max :: Integer
uint32Max = 4_294_967_295
uint64Max = 18_446_744_073_709_551_615

-- | @map_conversion_control_domain@ (@"MidgardCekMapConversionControlV1"@).
mapConversionControlDomain :: ByteString
mapConversionControlDomain = "MidgardCekMapConversionControlV1"

-- Machine state -----------------------------------------------------------------

-- | Unpack the 8 fields of a @MachineStateV1@ record by position.
pwithState ::
  Term s PData ->
  ( Term s PInteger ->
    Term s PInteger ->
    Term s PByteString ->
    Term s PByteString ->
    Term s PByteString ->
    Term s PInteger ->
    Term s PInteger ->
    Term s PInteger ->
    Term s r
  ) ->
  Term s r
pwithState st k =
  pats [0, 1, 2, 3, 4, 5, 6, 7] (pconstrFields st) $ \case
    [m, idx, focus, env, cont, aux, cpu, mem] ->
      k (pasInt # m) (pasInt # idx) (pasByteStr # focus) (pasByteStr # env) (pasByteStr # cont) (pasInt # aux) (pasInt # cpu) (pasInt # mem)
    _ -> perror

-- | Compare a @MachineStateV1@ @post@ field-by-field against 8 expected values.
ppostIs ::
  Term
    s
    ( PData
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PBool
    )
ppostIs = phoistAcyclic $ plam $ \post mode execIdx focus env cont aux cpu mem ->
  pwithState post $ \pm pidx pfocus penv pcont paux pcpu pmem ->
    pm #== mode
      #&& pidx #== execIdx
      #&& pfocus #== focus
      #&& penv #== env
      #&& pcont #== cont
      #&& paux #== aux
      #&& pcpu #== cpu
      #&& pmem #== mem

-- | @initial_state_v1(execution_index, focus_root)@.
pinitialState :: Term s (PInteger :--> PByteString :--> PData)
pinitialState = phoistAcyclic $ plam $ \execIdx focusRoot ->
  pconstrOf
    0
    [ pI 0
    , pI execIdx
    , pB focusRoot
    , pB (pconstant emptyEnvironmentRoot)
    , pB (pconstant emptyContinuationRoot)
    , pI 0
    , pI (pconstant startupCpu)
    , pI (pconstant startupMemory)
    ]

-- | @root_is_hash(root)@.
prootIsHash :: Term s (PByteString :--> PBool)
prootIsHash = phoistAcyclic $ plam $ \r -> plengthBS # r #== 32

-- | @state_is_well_formed(state)@.
pstateIsWellFormed :: Term s (PData :--> PBool)
pstateIsWellFormed = phoistAcyclic $ plam $ \st ->
  pwithState st $ \mode execIdx focus env cont aux cpu mem ->
    0 #<= mode
      #&& mode #<= pconstant modeSemanticBuiltin
      #&& 0 #<= execIdx
      #&& execIdx #<= pconstant uint32Max
      #&& prootIsHash # focus
      #&& prootIsHash # env
      #&& prootIsHash # cont
      #&& 0 #<= aux
      #&& aux #<= pconstant uint64Max
      #&& 0 #<= cpu
      #&& cpu #<= pconstant uint64Max
      #&& 0 #<= mem
      #&& mem #<= pconstant uint64Max

{- | @hash_state_v1(state)@. Every bound enforced by @state_is_well_formed@ is
checked by 'phashMachineState', so a single unpack validates and hashes @state@.
-}
phashState :: Term s (PData :--> PByteString)
phashState = phoistAcyclic $ plam $ \st ->
  pwithState st $ \mode execIdx focus env cont aux cpu mem ->
    phashMachineState # mode # execIdx # focus # env # cont # aux # cpu # mem

-- | @exact_state(pre, mode, focus, env, cont, aux, cpu_delta, memory_delta)@.
pexactState ::
  Term
    s
    ( PData
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PData
    )
pexactState = phoistAcyclic $ plam $ \pre mode focus env cont aux cpuDelta memDelta ->
  pats [1, 6, 7] (pconstrFields pre) $ \case
    [execIdxD, cpuD, memD] ->
      pconstrOf
        0
        [ pI mode
        , execIdxD
        , pB focus
        , pB env
        , pB cont
        , pI aux
        , pI (pasInt # cpuD + cpuDelta)
        , pI (pasInt # memD + memDelta)
        ]
    _ -> perror

-- | @exact_compute_successor(pre, mode, focus, env, cont, aux)@.
pexactComputeSuccessor ::
  Term
    s
    ( PData
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PInteger
        :--> PData
    )
pexactComputeSuccessor = phoistAcyclic $ plam $ \pre mode focus env cont aux ->
  pexactState # pre # mode # focus # env # cont # aux # pconstant machineStepCpu # pconstant machineStepMemory

-- | @error_successor(pre, reason)@.
perrorSuccessor :: Term s (PData :--> PInteger :--> PData)
perrorSuccessor = phoistAcyclic $ plam $ \pre reason ->
  pexactState
    # pre
    # pconstant modeHaltError
    # pconstant errorTermRoot
    # pconstant emptyEnvironmentRoot
    # pconstant emptyContinuationRoot
    # reason
    # 0
    # 0

-- Builtin force counts ----------------------------------------------------------

forceCounts :: ByteString
forceCounts =
  BS.pack
    [ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 -- 0..9
    , 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 -- 10..19
    , 0, 0, 0, 0, 0, 0, 1, 1, 1, 2 -- 20..29 (26..28 = 1, 29 = 2)
    , 2, 2, 1, 1, 1, 1, 1, 0, 0, 0 -- 30..39 (30..31 = 2, 32..36 = 1)
    , 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 -- 40..49
    , 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 -- 50..59
    , 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 -- 60..69
    , 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 -- 70..79
    , 0, 0, 0, 0, 0, 0, 0 -- 80..86
    , 0, 1, 1, 1, 1, 0, 0, 0, 0, 0, 0, 0, 0, 0 -- 87..100 (88..91 = 1)
    ]

-- | @builtin_force_count(tag)@ for tags @0 .. 100@; fails outside.
pbuiltinForceCount :: Term s (PInteger :--> PInteger)
pbuiltinForceCount = phoistAcyclic $ plam $ \tag -> pbyteAt (pconstant forceCounts) tag

-- Value, sequence and environment helpers ---------------------------------------

-- | @value_witness_hash(value)@ on @MachineValueWitnessV1@ (tags @0..5@).
pvalueWitnessHash :: Term s (PData :--> PByteString)
pvalueWitnessHash = phoistAcyclic $ plam $ \value ->
  pconstr value $ \tag fs ->
    pcaseInt
      tag
      [ pats [0, 1, 2, 3, 4] fs $ \case
          [tr, pr, plen, sr, mem] ->
            phashConstantValue # (pasByteStr # tr) # (pasByteStr # pr) # (pasInt # plen) # (pasByteStr # sr) # (pasInt # mem)
          _ -> perror
      , pats [0, 1] fs $ \case
          [body, env] -> phashLambdaValue # (pasByteStr # body) # (pasByteStr # env)
          _ -> perror
      , pats [0, 1] fs $ \case
          [body, env] -> phashDelayValue # (pasByteStr # body) # (pasByteStr # env)
          _ -> perror
      , pats [0, 1, 2] fs $ \case
          [t, cnt, root] -> phashConstrValue # (pasInt # t) # (pasInt # cnt) # (pasByteStr # root)
          _ -> perror
      , pats [0, 1, 2, 3] fs $ \case
          [t, forces, cnt, root] -> phashBuiltinValue # (pasInt # t) # (pasInt # forces) # (pasInt # cnt) # (pasByteStr # root)
          _ -> perror
      , phashBlsMillerLoopValue # (pasByteStr # pat 0 fs)
      ]

-- | @value_is_lambda_or_builtin(value)@: @LambdaValue@ (1) or @BuiltinValue@ (4) with @forces_remaining == 0@.
pvalueIsLambdaOrBuiltin :: Term s (PData :--> PBool)
pvalueIsLambdaOrBuiltin = phoistAcyclic $ plam $ \value ->
  pconstr value $ \tag fs -> tag #== 1 #|| (tag #== 4 #&& pasInt # pat 1 fs #== 0)

-- | @value_is_delay_or_forceable_builtin(value)@: @DelayValue@ (2) or @BuiltinValue@ (4) with @forces_remaining > 0@.
pvalueIsDelayOrForceableBuiltin :: Term s (PData :--> PBool)
pvalueIsDelayOrForceableBuiltin = phoistAcyclic $ plam $ \value ->
  pconstr value $ \tag fs ->
    tag #== 2 #|| (tag #== 4 #&& 0 #< pasInt # pat 1 fs)

-- | @value_is_case_scrutinee(value)@: @ConstantValue@ (0) or @ConstrValue@ (3).
pvalueIsCaseScrutinee :: Term s (PData :--> PBool)
pvalueIsCaseScrutinee = phoistAcyclic $ plam $ \value ->
  pconstr value $ \tag _ -> tag #== 3 #|| tag #== 0

-- | @linked_sequence_tail_is_well_formed(tail, length)@.
plinkedSequenceTailIsWellFormed :: Term s (PByteString :--> PInteger :--> PBool)
plinkedSequenceTailIsWellFormed = phoistAcyclic $ plam $ \t len ->
  pif (len #== 1) (t #== pconstant emptySequenceRoot) (pinvert (t #== pconstant emptySequenceRoot))

-- | @linked_sequence_root_is_well_formed(root, count)@.
plinkedSequenceRootIsWellFormed :: Term s (PByteString :--> PInteger :--> PBool)
plinkedSequenceRootIsWellFormed = phoistAcyclic $ plam $ \root count ->
  pif (count #== 0) (root #== pconstant emptySequenceRoot) (pinvert (root #== pconstant emptySequenceRoot))

-- | @environment_summary_matches(root, summary)@.
penvironmentSummaryMatches :: Term s (PByteString :--> PData :--> PBool)
penvironmentSummaryMatches = phoistAcyclic $ plam $ \root summary ->
  pconstr summary $ \tag fs ->
    pcaseInt
      tag
      [ root #== pconstant emptyEnvironmentRoot
      , pats [0, 1, 2] fs $ \case
          [valD, tailD, lenD] ->
            plet (pasInt # lenD) $ \len ->
              plet (pasByteStr # tailD) $ \t ->
                0 #< len
                  #&& root #== phashEnvironmentNode # (pasByteStr # valD) # t # len
                  #&& pif (len #== 1) (t #== pconstant emptyEnvironmentRoot) (pinvert (t #== pconstant emptyEnvironmentRoot))
          _ -> perror
      ]

-- | @environment_summary_length(summary)@.
penvironmentSummaryLength :: Term s (PData :--> PInteger)
penvironmentSummaryLength = phoistAcyclic $ plam $ \summary ->
  pconstr summary $ \tag fs ->
    pcaseInt tag [0, pasInt # pat 2 fs]

-- Map conversion control and node adapters --------------------------------------

-- | @encode_definite_bytes(b)@.
pencodeDefiniteBytes :: Term s (PByteString :--> PByteString)
pencodeDefiniteBytes = phoistAcyclic $ plam $ \b -> pbytesHead # (plengthBS # b) <> b

-- | @encode_map_conversion_control_v1(control)@.
pencodeMapConversionControl :: Term s (PData :--> PByteString)
pencodeMapConversionControl = phoistAcyclic $ plam $ \control ->
  pats [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11] (pconstrFields control) $ \case
    [tagD, resD, srcD, srcRemD, srcLenD, srcMemD, dstD, dstRemD, dstLenD, dstMemD, cpuD, memD] ->
      pconstant "\x8c"
        <> pserialiseData # tagD
        <> pencodeDefiniteBytes # (pasByteStr # resD)
        <> pencodeDefiniteBytes # (pasByteStr # srcD)
        <> pserialiseData # srcRemD
        <> pserialiseData # srcLenD
        <> pserialiseData # srcMemD
        <> pencodeDefiniteBytes # (pasByteStr # dstD)
        <> pserialiseData # dstRemD
        <> pserialiseData # dstLenD
        <> pserialiseData # dstMemD
        <> pserialiseData # cpuD
        <> pserialiseData # memD
    _ -> perror

-- | Check the well-formedness predicates on the 12 unpacked fields of @MapConversionControlV1@.
pcheckMapConversionFields ::
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PBool
pcheckMapConversionFields tag res src srcRem srcLen srcMem dst dstRem dstLen dstMem cpu mem =
  (tag #== 38 #|| tag #== 43)
    #&& prootIsHash # res
    #&& prootIsHash # src
    #&& prootIsHash # dst
    #&& 0 #<= srcRem
    #&& srcRem #== dstRem
    #&& 0 #<= srcLen
    #&& 0 #<= srcMem
    #&& 0 #<= dstLen
    #&& 0 #<= dstMem
    #&& 0 #<= cpu
    #&& 0 #<= mem
    #&& pif
      (srcRem #== 0)
      ( srcLen #== 0
          #&& srcMem #== 0
          #&& dstLen #== 0
          #&& dstMem #== 0
          #&& pif
            (tag #== 38)
            (src #== pconstant emptyDataListRoot #&& dst #== pconstant emptyDataPairRoot)
            (src #== pconstant emptyDataPairRoot #&& dst #== pconstant emptyDataListRoot)
      )
      (pconstant True)

-- | @map_conversion_control_is_well_formed_v1(control)@.
pmapConversionControlIsWellFormed :: Term s (PData :--> PBool)
pmapConversionControlIsWellFormed = phoistAcyclic $ plam $ \control ->
  pats [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11] (pconstrFields control) $ \case
    [tagD, resD, srcD, srcRemD, srcLenD, srcMemD, dstD, dstRemD, dstLenD, dstMemD, cpuD, memD] ->
      pcheckMapConversionFields
        (pasInt # tagD)
        (pasByteStr # resD)
        (pasByteStr # srcD)
        (pasInt # srcRemD)
        (pasInt # srcLenD)
        (pasInt # srcMemD)
        (pasByteStr # dstD)
        (pasInt # dstRemD)
        (pasInt # dstLenD)
        (pasInt # dstMemD)
        (pasInt # cpuD)
        (pasInt # memD)
    _ -> perror

{- | @hash_map_conversion_control_v1(control)@. Validates and hashes all 12
fields in a single unpack, skipping @pbytesHead@ on the verified 32-byte roots
and serialising @source_remaining == destination_remaining@ once.
-}
phashMapConversionControl :: Term s (PData :--> PByteString)
phashMapConversionControl = phoistAcyclic $ plam $ \control ->
  pats [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11] (pconstrFields control) $ \case
    [tagD, resD, srcD, srcRemD, srcLenD, srcMemD, dstD, dstRemD, dstLenD, dstMemD, cpuD, memD] ->
      plet (pasInt # tagD) $ \tag ->
        plet (pasByteStr # resD) $ \res ->
          plet (pasByteStr # srcD) $ \src ->
            plet (pasByteStr # dstD) $ \dst ->
              pguard
                ( pcheckMapConversionFields
                    tag
                    res
                    src
                    (pasInt # srcRemD)
                    (pasInt # srcLenD)
                    (pasInt # srcMemD)
                    dst
                    (pasInt # dstRemD)
                    (pasInt # dstLenD)
                    (pasInt # dstMemD)
                    (pasInt # cpuD)
                    (pasInt # memD)
                )
                $ plet (pserialiseData # srcRemD)
                $ \remCbor ->
                  pblake2b_256
                    # ( pconstant (mapConversionControlDomain <> "\x8c")
                          <> pif (tag #== 38) (pconstant "\x18\x26\x58\x20") (pconstant "\x18\x2b\x58\x20")
                          <> res
                          <> pconstant "\x58\x20"
                          <> src
                          <> remCbor
                          <> pserialiseData # srcLenD
                          <> pserialiseData # srcMemD
                          <> pconstant "\x58\x20"
                          <> dst
                          <> remCbor
                          <> pserialiseData # dstLenD
                          <> pserialiseData # dstMemD
                          <> pserialiseData # cpuD
                          <> pserialiseData # memD
                      )
    _ -> perror

-- | @list_sequence_from_node_v1(node)@ (reused from "Midgard.Lib.Cek.Builtin.Semantic.Core").
plistSequenceFromNode :: Term s (PData :--> PData)
plistSequenceFromNode = pdataSequenceFromListNode

-- | @map_sequence_from_node_v1(node)@ for a @MapData@ node (tag 2).
pmapSequenceFromNode :: Term s (PData :--> PData)
pmapSequenceFromNode = phoistAcyclic $ plam $ \node ->
  pconstr node $ \tag fs ->
    pguard (tag #== 2) $
      pats [0, 1, 2, 3] fs $ \case
        [entriesCountD, entriesRootD, cborLenD, memD] ->
          plet (pasInt # entriesCountD) $ \entriesCount ->
            plet
              ( pif
                  (entriesCount #< 24)
                  1
                  (pif (entriesCount #<= 255) 2 (pif (entriesCount #<= 65535) 3 5))
              )
              $ \headerLen ->
                pconstrOf
                  0
                  [ entriesRootD
                  , entriesCountD
                  , pI (pasInt # cborLenD - headerLen)
                  , pI (pasInt # memD - 4)
                  ]
        _ -> perror

-- Compute and lookup step verifiers ---------------------------------------------

-- | @verify_compute_step(pre, post, witness)@.
pverifyComputeStep :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyComputeStep = phoistAcyclic $ plam $ \pre post witness ->
  pconstr witness $ \tag fs ->
    let withPre k =
          pats [1, 2, 3, 4, 6, 7] (pconstrFields pre) $ \case
            [execIdxD, focusD, envD, contD, cpuD, memD] ->
              plet (pasInt # execIdxD) $ \preExec ->
                plet (pasByteStr # focusD) $ \preFocus ->
                  plet (pasByteStr # envD) $ \preEnv ->
                    plet (pasByteStr # contD) $ \preCont ->
                      plet (pasInt # cpuD) $ \preCpu ->
                        plet (pasInt # memD) $ \preMem ->
                          let postCompute mode focus env cont aux =
                                ppostIs
                                  # post
                                  # mode
                                  # preExec
                                  # focus
                                  # env
                                  # cont
                                  # aux
                                  # (preCpu + pconstant machineStepCpu)
                                  # (preMem + pconstant machineStepMemory)
                              postReturn valRoot =
                                postCompute
                                  (pconstant modeReturn)
                                  valRoot
                                  (pconstant emptyEnvironmentRoot)
                                  preCont
                                  0
                              postError reason =
                                ppostIs
                                  # post
                                  # pconstant modeHaltError
                                  # preExec
                                  # pconstant errorTermRoot
                                  # pconstant emptyEnvironmentRoot
                                  # pconstant emptyContinuationRoot
                                  # reason
                                  # preCpu
                                  # preMem
                           in k preFocus preEnv preCont postCompute postReturn postError
            _ -> perror
     in pif
          (tag #== 40)
          -- ComputeContextConstant { value_root }
          ( withPre $ \preFocus _ _ _ postReturn _ ->
              plet (pasByteStr # pat 0 fs) $ \valRoot ->
                preFocus #== phashContextConstantTerm # valRoot
                  #&& postReturn valRoot
          )
          ( pif
              (0 #<= tag #&& tag #<= 10)
              ( withPre $ \preFocus preEnv preCont postCompute postReturn postError ->
                  pcaseInt
                    tag
                    [ -- 0: ComputeVariable { index }
                      plet (pasInt # pat 0 fs) $ \idx ->
                        preFocus #== phashVariableTerm # idx
                          #&& pif
                            (idx #== 0)
                            (postError (pconstant errorUnboundVariable))
                            (postCompute (pconstant modeLookup) preEnv preEnv preCont (idx - 1))
                    , -- 1: ComputeConstant { value_root }
                      plet (pasByteStr # pat 0 fs) $ \valRoot ->
                        preFocus #== phashConstantTerm # valRoot
                          #&& postReturn valRoot
                    , -- 2: ComputeLambda { body }
                      plet (pasByteStr # pat 0 fs) $ \body ->
                        preFocus #== phashLambdaTerm # body
                          #&& postReturn (phashLambdaValue # body # preEnv)
                    , -- 3: ComputeDelay { body }
                      plet (pasByteStr # pat 0 fs) $ \body ->
                        preFocus #== phashDelayTerm # body
                          #&& postReturn (phashDelayValue # body # preEnv)
                    , -- 4: ComputeApplication { function, argument }
                      pats [0, 1] fs $ \case
                        [fnD, argD] ->
                          plet (pasByteStr # fnD) $ \fn ->
                            plet (pasByteStr # argD) $ \arg ->
                              preFocus #== phashApplicationTerm # fn # arg
                                #&& postCompute (pconstant modeCompute) fn preEnv (phashApplyArgumentContinuation # arg # preEnv # preCont) 0
                        _ -> perror
                    , -- 5: ComputeForce { term }
                      plet (pasByteStr # pat 0 fs) $ \term ->
                        preFocus #== phashForceTerm # term
                          #&& postCompute (pconstant modeCompute) term preEnv (phashForceContinuation # preCont) 0
                    , -- 6: ComputeError
                      preFocus #== pconstant errorTermRoot
                        #&& postError (pconstant errorExplicit)
                    , -- 7: ComputeBuiltin { tag }
                      plet (pasInt # pat 0 fs) $ \btag ->
                        preFocus #== phashBuiltinTerm # btag
                          #&& postReturn (phashBuiltinValue # btag # (pbuiltinForceCount # btag) # 0 # pconstant emptySequenceRoot)
                    , -- 8: ComputeConstrEmpty { tag }
                      plet (pasInt # pat 0 fs) $ \ctag ->
                        preFocus #== phashConstrTerm # ctag # 0 # pconstant emptySequenceRoot
                          #&& postReturn (phashConstrValue # ctag # 0 # pconstant emptySequenceRoot)
                    , -- 9: ComputeConstrNonEmpty { tag, terms_count, first_term, remaining_terms_root }
                      pats [0, 1, 2, 3] fs $ \case
                        [ctagD, countD, firstD, remD] ->
                          plet (pasInt # ctagD) $ \ctag ->
                            plet (pasInt # countD) $ \termsCount ->
                              plet (pasByteStr # firstD) $ \firstTerm ->
                                plet (pasByteStr # remD) $ \remRoot ->
                                  0 #< termsCount
                                    #&& plinkedSequenceTailIsWellFormed # remRoot # termsCount
                                    #&& preFocus #== phashConstrTerm # ctag # termsCount # (phashSequenceNode # firstTerm # remRoot # termsCount)
                                    #&& postCompute
                                      (pconstant modeCompute)
                                      firstTerm
                                      preEnv
                                      ( phashConstrContinuation
                                          # ctag
                                          # (termsCount - 1)
                                          # remRoot
                                          # 0
                                          # pconstant emptySequenceRoot
                                          # preEnv
                                          # preCont
                                      )
                                      0
                        _ -> perror
                    , -- 10: ComputeCase { scrutinee, branches_count, branches_root }
                      pats [0, 1, 2] fs $ \case
                        [scrutD, countD, rootD] ->
                          plet (pasByteStr # scrutD) $ \scrut ->
                            plet (pasInt # countD) $ \brCount ->
                              plet (pasByteStr # rootD) $ \brRoot ->
                                0 #<= brCount
                                  #&& plinkedSequenceRootIsWellFormed # brRoot # brCount
                                  #&& preFocus #== phashCaseTerm # scrut # brCount # brRoot
                                  #&& postCompute (pconstant modeCompute) scrut preEnv (phashCaseContinuation # brCount # brRoot # preEnv # preCont) 0
                        _ -> perror
                    ]
              )
              (pconstant False)
          )

-- | @verify_lookup_step(pre, post, witness)@.
pverifyLookupStep :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyLookupStep = phoistAcyclic $ plam $ \pre post witness ->
  pconstr witness $ \tag fs ->
    pif
      (tag #== 11)
      -- LookupEnvironment { value, tail, length }
      ( pats [0, 1, 2] fs $ \case
          [valD, tailD, lenD] ->
            plet (pasInt # lenD) $ \len ->
              0 #< len
                #&& pats [1, 2, 3, 4, 5, 6, 7] (pconstrFields pre)
                  ( \case
                      [execIdxD, focusD, envD, contD, auxD, cpuD, memD] ->
                        plet (pasByteStr # valD) $ \val ->
                          plet (pasByteStr # tailD) $ \t ->
                            plet (pasByteStr # focusD) $ \preFocus ->
                              preFocus #== phashEnvironmentNode # val # t # len
                                #&& pasByteStr # envD #== preFocus
                                #&& pif (len #== 1) (t #== pconstant emptyEnvironmentRoot) (pinvert (t #== pconstant emptyEnvironmentRoot))
                                #&& plet
                                  (pasInt # auxD)
                                  ( \preAux ->
                                      pif
                                        (preAux #== 0)
                                        ( ppostIs
                                            # post
                                            # pconstant modeReturn
                                            # (pasInt # execIdxD)
                                            # val
                                            # pconstant emptyEnvironmentRoot
                                            # (pasByteStr # contD)
                                            # 0
                                            # (pasInt # cpuD)
                                            # (pasInt # memD)
                                        )
                                        ( ppostIs
                                            # post
                                            # pconstant modeLookup
                                            # (pasInt # execIdxD)
                                            # t
                                            # t
                                            # (pasByteStr # contD)
                                            # (preAux - 1)
                                            # (pasInt # cpuD)
                                            # (pasInt # memD)
                                        )
                                  )
                      _ -> perror
                  )
          _ -> perror
      )
      ( pif
          (tag #== 12)
          -- LookupEmptyEnvironment
          ( pats [1, 2, 3, 6, 7] (pconstrFields pre) $ \case
              [execIdxD, focusD, envD, cpuD, memD] ->
                pasByteStr # focusD #== pconstant emptyEnvironmentRoot
                  #&& pasByteStr # envD #== pconstant emptyEnvironmentRoot
                  #&& ppostIs
                    # post
                    # pconstant modeHaltError
                    # (pasInt # execIdxD)
                    # pconstant errorTermRoot
                    # pconstant emptyEnvironmentRoot
                    # pconstant emptyContinuationRoot
                    # pconstant errorUnboundVariable
                    # (pasInt # cpuD)
                    # (pasInt # memD)
              _ -> perror
          )
          (pconstant False)
      )
