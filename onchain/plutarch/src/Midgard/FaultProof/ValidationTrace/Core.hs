{- | Core validation-trace primitives (K079-vt-core): ports

* @onchain/aiken/lib/midgard/validation-trace-v1.ak@ (100% — machine state
  well-formedness, CBOR encoding, hashing, work-witness / rejection-code /
  validation-context hashing, trace Merkle leaves/branches/depth/proofs);
* @onchain/aiken/lib/midgard/validation-dispute-v1.ak@ (100% — dispute timing
  and fee-reserve constants, 'pcaseCanOpen', 'pnextTurn', 'pcharge');
* @onchain/aiken/lib/midgard/validation-case-v1.ak@ (base slice — 'threadVersion';
  the remaining 226 live lines of case/thread transitions belong to @K080-vt-case@);
* @onchain/aiken/lib/midgard/validation-machine/shared.ak@ (base K079 slice,
  lines 28-146 — 'pstructuralTransitionIsValid'; the remaining 503 live lines
  of terminal witnesses, min-Ada, validity intervals, signers, script discovery
  and CEK helpers belong to @P084@, @K085-vm-decode@ and @K086-vm-shared@).

Precondition notes for callers: functions taking a @ValidationMachineStateV1@,
@ValidationTraceProof@, or @ValidationOneStepWitnessV1@ as raw @Data@ read
fields by position (D1) and expect well-typed Aiken representations (matching
the probe's typed redeemer; on-chain callers authenticate states via their hash
or write them under a validated thread token).
-}
module Midgard.FaultProof.ValidationTrace.Core (
  -- * Validation trace constants and tags
  machineVersion,
  maxMachineStepCount,
  noRejectionCodeHash,
  threadVersion,
  phaseCanonicalDecode,
  phaseCompactBinding,
  phaseStaticLedgerRules,
  phaseInputSets,
  phaseSignatures,
  phasePhaseANativeScripts,
  phasePhaseAScriptPreconditions,
  phaseResolveInputs,
  phaseScriptSources,
  phaseNativeScripts,
  phaseScriptIntegrity,
  phaseCek,
  phaseValueAndMint,
  phaseTerminal,
  verdictPending,
  verdictAccepted,
  verdictRejected,
  sourceKindNormal,
  sourceKindForced,

  -- * Dispute constants and tags
  maxThreadChargedMoves,
  maxDisputeDurationMilliseconds,
  threadFeeReserveLovelace,
  caseOpenWindowMilliseconds,
  turnAwaitingOperator,
  turnAwaitingChallenger,
  turnReadyForOneStep,
  winnerDefenderWins,
  winnerChallengerWins,
  winnerNeitherClaimValid,

  -- * Validation machine state & trace proofs (@validation_trace_v1@)
  pconstrTag,
  pmachineStateIsWellFormed,
  pencodeMachineState,
  phashMachineState,
  phashWorkWitness,
  phashRejectionCode,
  phashValidationContext,
  ptraceLeafHash,
  ptraceBranchHash,
  ptraceDepth,
  pverifyTraceProofAgainstRoot,

  -- * Dispute arithmetic (@validation_dispute_v1@)
  pcaseCanOpen,
  pnextTurn,
  pcharge,

  -- * Structural transition (@validation_machine/shared@ K079 slice)
  pstructuralTransitionIsValid,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Env (Env (..))
import Midgard.Lib.Data (
  pcaseInt,
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  (#&&),
  (#/=),
  (#||),
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Constants & tags ------------------------------------------------------------

machineVersion :: Integer
machineVersion = 1

maxMachineStepCount :: Integer
maxMachineStepCount = 4_294_967_295

noRejectionCodeHash :: ByteString
noRejectionCodeHash = BS.replicate 32 0

-- | @validation_case_v1.thread_version@ (base slice reached by K079).
threadVersion :: Integer
threadVersion = 1

phaseCanonicalDecode, phaseCompactBinding, phaseStaticLedgerRules, phaseInputSets :: Integer
phaseSignatures, phasePhaseANativeScripts, phasePhaseAScriptPreconditions :: Integer
phaseResolveInputs, phaseScriptSources, phaseNativeScripts, phaseScriptIntegrity :: Integer
phaseCek, phaseValueAndMint, phaseTerminal :: Integer
phaseCanonicalDecode = 0
phaseCompactBinding = 1
phaseStaticLedgerRules = 2
phaseInputSets = 3
phaseSignatures = 4
phasePhaseANativeScripts = 5
phasePhaseAScriptPreconditions = 6
phaseResolveInputs = 7
phaseScriptSources = 8
phaseNativeScripts = 9
phaseScriptIntegrity = 10
phaseCek = 11
phaseValueAndMint = 12
phaseTerminal = 13

verdictPending, verdictAccepted, verdictRejected :: Integer
verdictPending = 0
verdictAccepted = 1
verdictRejected = 2

sourceKindNormal, sourceKindForced :: Integer
sourceKindNormal = 0
sourceKindForced = 1

maxThreadChargedMoves :: Env -> Integer
maxThreadChargedMoves env = 2 * env.maxBisectionRounds + 3

maxDisputeDurationMilliseconds :: Env -> Integer
maxDisputeDurationMilliseconds env =
  2 * env.disputeSideClockMilliseconds
    + 2 * maxThreadChargedMoves env * env.disputeMaxValidityRangeMilliseconds
    + env.disputeResolutionAllowanceMilliseconds

threadFeeReserveLovelace :: Env -> Integer
threadFeeReserveLovelace env = maxThreadChargedMoves env * env.maxDisputeMoveFeeLovelace

caseOpenWindowMilliseconds :: Env -> Integer
caseOpenWindowMilliseconds env = env.blockMaturityDurationV1 `div` 2

turnAwaitingOperator, turnAwaitingChallenger, turnReadyForOneStep :: Integer
turnAwaitingOperator = 0
turnAwaitingChallenger = 1
turnReadyForOneStep = 2

winnerDefenderWins, winnerChallengerWins, winnerNeitherClaimValid :: Integer
winnerDefenderWins = 0
winnerChallengerWins = 1
winnerNeitherClaimValid = 2

stateHashDomain :: ByteString
stateHashDomain = "MidgardValidationMachineStateV1"

traceLeafDomain :: ByteString
traceLeafDomain = "MidgardValidationTraceLeafV1"

traceBranchDomain :: ByteString
traceBranchDomain = "MidgardValidationTraceBranchV1"

workWitnessDomain :: ByteString
workWitnessDomain = "MidgardValidationWorkWitnessV1"

rejectionCodeDomain :: ByteString
rejectionCodeDomain = "MidgardValidationRejectCodeV1"

validationContextDomain :: ByteString
validationContextDomain = "MidgardValidationContextV1"

pnoRejectionCodeHash :: Term s PByteString
pnoRejectionCodeHash = phoistAcyclic $ pconstant noRejectionCodeHash

-- Helpers ---------------------------------------------------------------------

-- | Constructor index of a @Constr@ value.
pconstrTag :: Term s PData -> Term s PInteger
pconstrTag d = pconstr d (\tag _ -> tag)

pverdictRejectionValid :: Term s PInteger -> Term s PByteString -> Term s PBool
pverdictRejectionValid verdictTag rejHash =
  plengthBS # rejHash #== 32
    #&& pif
      (verdictTag #== pconstant verdictRejected)
      (pinvertBsEq rejHash pnoRejectionCodeHash)
      (rejHash #== pnoRejectionCodeHash)
  where
    pinvertBsEq a b = pif (a #== b) (pconstant False) (pconstant True)

-- | @validation_trace_v1.machine_state_is_well_formed@.
pmachineStateIsWellFormed :: Term s (PData :--> PBool)
pmachineStateIsWellFormed = phoistAcyclic $ plam $ \stateData ->
  pfieldsN 14 (pconstrFields stateData) $ \case
    [verD, ekhD, txIdD, txCommD, ctxHashD, _srcD, priorRootD, _phaseD, pcD, workRootD, cpuD, memD, verdictD, rejD] -> \_ ->
      pasInt # verD #== pconstant machineVersion
        #&& plengthBS # (pasByteStr # ekhD) #== 32
        #&& plengthBS # (pasByteStr # txIdD) #== 32
        #&& plengthBS # (pasByteStr # txCommD) #== 32
        #&& plengthBS # (pasByteStr # ctxHashD) #== 32
        #&& plengthBS # (pasByteStr # priorRootD) #== 32
        #&& plet (pasInt # pcD) (\pc -> 0 #<= pc #&& pc #<= pconstant maxMachineStepCount)
        #&& plengthBS # (pasByteStr # workRootD) #== 32
        #&& 0 #<= pasInt # cpuD
        #&& 0 #<= pasInt # memD
        #&& pverdictRejectionValid (pconstrTag verdictD) (pasByteStr # rejD)
    _ -> \_ -> error "pfieldsN 14 binds fourteen fields"

{- | Shared body for 'pencodeMachineState' and 'phashMachineState', fusing the
leading prefix (@\"\\x8e\\x01\\x58\\x20\"@ or @stateHashDomain <> \"\\x8e\\x01\\x58\\x20\"@)
into one constant and serializing @program_counter@, @execution_cpu@, and
@execution_memory@ directly from their raw @I@ @Data@ via @serialiseData@.
-}
pencodeMachineStatePrefixed :: ByteString -> Term s PData -> Term s PByteString
pencodeMachineStatePrefixed leadingPrefix stateData =
  pfieldsN 14 (pconstrFields stateData) $ \case
    [verD, ekhD, txIdD, txCommD, ctxHashD, srcD, priorRootD, phaseD, pcD, workRootD, cpuD, memD, verdictD, rejD] -> \_ ->
      plet (pasByteStr # ekhD) $ \ekh ->
        plet (pasByteStr # txIdD) $ \txId ->
          plet (pasByteStr # txCommD) $ \txComm ->
            plet (pasByteStr # ctxHashD) $ \ctxHash ->
              plet (pconstrTag srcD) $ \srcTag ->
                plet (pasByteStr # priorRootD) $ \priorRoot ->
                  plet (pconstrTag phaseD) $ \phaseTag ->
                    plet (pasInt # pcD) $ \pc ->
                      plet (pasByteStr # workRootD) $ \workRoot ->
                        plet (pconstrTag verdictD) $ \verdictTag ->
                          plet (pasByteStr # rejD) $ \rej ->
                            pguard
                              ( pasInt # verD #== pconstant machineVersion
                                  #&& 0 #<= pc
                                  #&& pc #<= pconstant maxMachineStepCount
                                  #&& 0 #<= pasInt # cpuD
                                  #&& 0 #<= pasInt # memD
                                  #&& 0 #<= srcTag
                                  #&& srcTag #<= 1
                                  #&& 0 #<= phaseTag
                                  #&& phaseTag #<= pconstant phaseTerminal
                                  #&& 0 #<= verdictTag
                                  #&& verdictTag #<= pconstant verdictRejected
                                  #&& pverdictRejectionValid verdictTag rej
                                  #&& plengthBS # ekh #== 32
                                  #&& plengthBS # txId #== 32
                                  #&& plengthBS # txComm #== 32
                                  #&& plengthBS # ctxHash #== 32
                                  #&& plengthBS # priorRoot #== 32
                                  #&& plengthBS # workRoot #== 32
                              )
                              $ plet (pconstant "\x58\x20")
                              $ \h32 ->
                                pconstant leadingPrefix
                                  <> ekh
                                  <> h32
                                  <> txId
                                  <> h32
                                  <> txComm
                                  <> h32
                                  <> ctxHash
                                  <> ( pconsByte
                                         # srcTag
                                         # ( h32
                                               <> priorRoot
                                               <> ( pconsByte
                                                      # phaseTag
                                                      # ( (pserialiseData # pcD)
                                                            <> h32
                                                            <> workRoot
                                                            <> (pserialiseData # cpuD)
                                                            <> (pserialiseData # memD)
                                                            <> (pconsByte # verdictTag # (h32 <> rej))
                                                        )
                                                  )
                                           )
                                     )
    _ -> \_ -> error "pfieldsN 14 binds fourteen fields"

-- | @validation_trace_v1.encode_machine_state@.
pencodeMachineState :: Term s (PData :--> PByteString)
pencodeMachineState = phoistAcyclic $ plam $ pencodeMachineStatePrefixed "\x8e\x01\x58\x20"

-- | @validation_trace_v1.hash_machine_state@.
phashMachineState :: Term s (PData :--> PByteString)
phashMachineState = phoistAcyclic $ plam $ \stateData ->
  pblake2b_256 # pencodeMachineStatePrefixed (stateHashDomain <> "\x8e\x01\x58\x20") stateData

{- | @validation_trace_v1.hash_work_witness@, taking the @ValidationPhase@ tag
(0..13), @program_counter@, and @witness_cbor@. Uses @serialiseData@ for
@witness_cbor@ so inputs over 64 bytes match Aiken's indefinite-length 64-byte
chunking byte for byte.
-}
phashWorkWitness :: Term s (PInteger :--> PInteger :--> PByteString :--> PByteString)
phashWorkWitness = phoistAcyclic $ plam $ \phaseTag pc witnessCbor ->
  pguard (0 #<= phaseTag #&& phaseTag #<= pconstant phaseTerminal #&& 0 #<= pc #&& pc #<= pconstant maxMachineStepCount) $
    pblake2b_256
      # ( pconstant (workWitnessDomain <> "\x83")
            <> ( pconsByte
                   # phaseTag
                   # ((pserialiseData # pforgetData (pdata pc)) <> (pserialiseData # pforgetData (pdata witnessCbor)))
               )
        )

-- | @validation_trace_v1.hash_rejection_code@. Takes @RejectionReasonV1@ as @Data@.
phashRejectionCode :: Term s PData -> Term s PByteString
phashRejectionCode reason =
  pblake2b_256 # (pconstant rejectionCodeDomain <> (pserialiseData # reason))

-- | @validation_trace_v1.hash_validation_context@.
phashValidationContext :: Term s PByteString -> Term s PByteString
phashValidationContext contextCbor =
  pblake2b_256 # (pconstant validationContextDomain <> contextCbor)

{- | @validation_trace_v1.trace_leaf_hash@. Matches Aiken verbatim: does not
enforce a 32-byte length check on @state_hash@ (callers such as
'pverifyTraceProofAgainstRoot' check it themselves).
-}
ptraceLeafHash :: Term s PByteString -> Term s PByteString
ptraceLeafHash stateHash =
  pblake2b_256 # (pconstant traceLeafDomain <> stateHash)

-- | @validation_trace_v1.trace_branch_hash@. Fails if either child is not 32 bytes.
ptraceBranchHash :: Term s (PByteString :--> PByteString :--> PByteString)
ptraceBranchHash = phoistAcyclic $ plam $ \left right ->
  pguard (plengthBS # left #== 32 #&& plengthBS # right #== 32) $
    pblake2b_256 # (pconstant traceBranchDomain <> left <> right)

-- | @validation_trace_v1.trace_depth@.
ptraceDepth :: Term s (PInteger :--> PInteger)
ptraceDepth = phoistAcyclic $ plam $ \stepCount ->
  plet (stepCount + 1) $ \stateCount ->
    ( pfix $ \self -> plam $ \cap depth ->
        pif (stateCount #<= cap) depth (self # (cap + cap) # (depth + 1))
    )
      # 1
      # 0

plistLen :: Term s (PBuiltinList PData :--> PInteger)
plistLen = phoistAcyclic $ plam $ \xs ->
  ( pfix $ \self -> plam $ \acc ys ->
      pcaseList ys acc (\_ rest -> self # (acc + 1) # rest)
  )
    # 0
    # xs

pfoldTracePath :: Term s (PBuiltinList PData :--> PInteger :--> PByteString :--> PByteString)
pfoldTracePath = phoistAcyclic $
  pfix $ \self -> plam $ \siblings idx h ->
    pcaseList siblings h $ \sibD rest ->
      plet (pasByteStr # sibD) $ \sib ->
        plet
          ( pif
              (pmod # idx # 2 #== 0)
              (ptraceBranchHash # h # sib)
              (ptraceBranchHash # sib # h)
          )
          $ \parent ->
            self # rest # (pdiv # idx # 2) # parent

{- | @validation_trace_v1.verify_trace_proof_against_root@. Preserves Aiken's
exact short-circuit order: wrong sibling count returns @False@ without hashing
malformed sibling elements, while a non-32-byte sibling at exact depth fails in
'ptraceBranchHash'.
-}
pverifyTraceProofAgainstRoot :: Term s (PByteString :--> PInteger :--> PData :--> PBool)
pverifyTraceProofAgainstRoot = phoistAcyclic $ plam $ \traceRoot stepCount proofData ->
  pfieldsN 3 (pconstrFields proofData) $ \case
    [idxD, stateHashD, siblingsD] -> \_ ->
      1 #<= stepCount
        #&& stepCount #<= pconstant maxMachineStepCount
        #&& plengthBS # traceRoot #== 32
        #&& plet (pasInt # idxD)
          ( \stateIndex ->
              0 #<= stateIndex
                #&& stateIndex #<= stepCount
                #&& plet (pasByteStr # stateHashD)
                  ( \stateHash ->
                      plengthBS # stateHash #== 32
                        #&& plet (pasList # siblingsD)
                          ( \siblings ->
                              plistLen # siblings #== ptraceDepth # stepCount
                                #&& pfoldTracePath # siblings # stateIndex # ptraceLeafHash stateHash #== traceRoot
                          )
                  )
          )
    _ -> \_ -> error "pfieldsN 3 binds three fields"

-- Dispute arithmetic (@validation_dispute_v1@) --------------------------------

-- | @validation_dispute_v1.case_can_open@.
pcaseCanOpen :: Env -> Term s (PInteger :--> PInteger :--> PBool)
pcaseCanOpen env = plam $ \currentTimeUpper blockEnd ->
  currentTimeUpper #<= blockEnd + pconstant (caseOpenWindowMilliseconds env)

-- | @validation_dispute_v1.next_turn@, returning @DisputeTurn@ as @Data@.
pnextTurn :: Term s (PInteger :--> PInteger :--> PData)
pnextTurn = phoistAcyclic $ plam $ \low high ->
  pif
    (high #== low + 1)
    (pconstant (Constr turnReadyForOneStep []))
    (pconstrOf turnAwaitingOperator [pforgetData (pdata (low + pdiv # (high - low) # 2))])

-- | @validation_dispute_v1.charge@. Fails when elapsed time exceeds @clock@.
pcharge :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger)
pcharge = phoistAcyclic $ plam $ \clock turnStartedAt currentTimeLower ->
  plet (pif (turnStartedAt #< currentTimeLower) (currentTimeLower - turnStartedAt) 0) $ \elapsed ->
    pguard (elapsed #<= clock) (clock - elapsed)

-- Structural transition (@validation_machine/shared@ K079 slice) --------------

pvalidRunningPhaseEdge :: Term s (PInteger :--> PInteger :--> PBool)
pvalidRunningPhaseEdge = phoistAcyclic $ plam $ \preP postP ->
  pcaseInt
    preP
    [ postP #== 0 #|| postP #== 1 -- 0: CanonicalDecode
    , postP #== 2 -- 1: CompactBinding
    , postP #== 3 -- 2: StaticLedgerRules
    , postP #== 3 #|| postP #== 4 -- 3: InputSets
    , postP #== 4 #|| postP #== 5 -- 4: Signatures
    , postP #== 5 #|| postP #== 6 #|| postP #== 9 -- 5: PhaseANativeScripts
    , postP #== 6 #|| postP #== 7 -- 6: PhaseAScriptPreconditions
    , postP #== 7 #|| postP #== 8 -- 7: ResolveInputs
    , postP #== 8 #|| postP #== 9 -- 8: ScriptSources
    , postP #== 5 #|| postP #== 9 #|| postP #== 10 -- 9: NativeScripts
    , postP #== 10 #|| postP #== 11 -- 10: ScriptIntegrity
    , postP #== 11 #|| postP #== 12 -- 11: Cek
    , postP #== 12 -- 12: ValueAndMint
    , pconstant False -- 13: Terminal
    ]

{- | @validation_machine/shared.structural_transition_is_valid@.
Unpacks @pre@ and @post@ once each (instead of walking each 14-field record four
times for well-formedness, immutable context, phase edges, and budget progress).
-}
pstructuralTransitionIsValid :: Term s (PData :--> PData :--> PBool)
pstructuralTransitionIsValid = phoistAcyclic $ plam $ \preData witnessData ->
  pfieldsN 2 (pconstrFields witnessData) $ \case
    [workWitnessCborD, postData] -> \_ ->
      pfieldsN 14 (pconstrFields preData) $ \case
        [pVerD, pEkhD, pTxIdD, pTxCommD, pCtxD, pSrcD, pPriorD, pPhaseD, pPcD, pWorkD, pCpuD, pMemD, pVerdD, pRejD] -> \_ ->
          pfieldsN 14 (pconstrFields postData) $ \case
            [qVerD, qEkhD, qTxIdD, qTxCommD, qCtxD, qSrcD, qPriorD, qPhaseD, qPcD, qWorkD, qCpuD, qMemD, qVerdD, qRejD] -> \_ ->
              plet (pasByteStr # pEkhD) $ \pEkh ->
                plet (pasByteStr # pTxIdD) $ \pTxId ->
                  plet (pasByteStr # pTxCommD) $ \pTxComm ->
                    plet (pasByteStr # pCtxD) $ \pCtx ->
                      plet (pasByteStr # pPriorD) $ \pPrior ->
                        plet (pasInt # pPcD) $ \pPc ->
                          plet (pasByteStr # pWorkD) $ \pWork ->
                            plet (pasInt # pCpuD) $ \pCpu ->
                              plet (pasInt # pMemD) $ \pMem ->
                                plet (pconstrTag pVerdD) $ \pVerd ->
                                  plet (pasByteStr # pRejD) $ \pRej ->
                                    plet (pasByteStr # qEkhD) $ \qEkh ->
                                      plet (pasByteStr # qTxIdD) $ \qTxId ->
                                        plet (pasByteStr # qTxCommD) $ \qTxComm ->
                                          plet (pasByteStr # qCtxD) $ \qCtx ->
                                            plet (pasByteStr # qPriorD) $ \qPrior ->
                                              plet (pasInt # qPcD) $ \qPc ->
                                                plet (pasByteStr # qWorkD) $ \qWork ->
                                                  plet (pasInt # qCpuD) $ \qCpu ->
                                                    plet (pasInt # qMemD) $ \qMem ->
                                                      plet (pconstrTag qVerdD) $ \qVerd ->
                                                        plet (pasByteStr # qRejD) $ \qRej ->
                                                          -- pre well-formed
                                                          pasInt # pVerD #== pconstant machineVersion
                                                            #&& plengthBS # pEkh #== 32
                                                            #&& plengthBS # pTxId #== 32
                                                            #&& plengthBS # pTxComm #== 32
                                                            #&& plengthBS # pCtx #== 32
                                                            #&& plengthBS # pPrior #== 32
                                                            #&& 0 #<= pPc
                                                            #&& pPc #<= pconstant maxMachineStepCount
                                                            #&& plengthBS # pWork #== 32
                                                            #&& 0 #<= pCpu
                                                            #&& 0 #<= pMem
                                                            #&& pverdictRejectionValid pVerd pRej
                                                            -- post well-formed
                                                            #&& pasInt # qVerD #== pconstant machineVersion
                                                            #&& plengthBS # qEkh #== 32
                                                            #&& plengthBS # qTxId #== 32
                                                            #&& plengthBS # qTxComm #== 32
                                                            #&& plengthBS # qCtx #== 32
                                                            #&& plengthBS # qPrior #== 32
                                                            #&& 0 #<= qPc
                                                            #&& qPc #<= pconstant maxMachineStepCount
                                                            #&& plengthBS # qWork #== 32
                                                            #&& 0 #<= qCpu
                                                            #&& 0 #<= qMem
                                                            #&& pverdictRejectionValid qVerd qRej
                                                            -- transition invariants
                                                            #&& pVerd #== pconstant verdictPending
                                                            #&& qPc #== pPc + 1
                                                            #&& pEkh #== qEkh
                                                            #&& pTxId #== qTxId
                                                            #&& pTxComm #== qTxComm
                                                            #&& pCtx #== qCtx
                                                            #&& pconstrTag pSrcD #== pconstrTag qSrcD
                                                            #&& pPrior #== qPrior
                                                            #&& plet (pconstrTag pPhaseD)
                                                              ( \pPhase ->
                                                                  plet (pconstrTag qPhaseD) $ \qPhase ->
                                                                    pif
                                                                      (qPhase #== pconstant phaseTerminal)
                                                                      (qVerd #/= pconstant verdictPending #&& pPhase #/= pconstant phaseTerminal)
                                                                      (qVerd #== pconstant verdictPending #&& pvalidRunningPhaseEdge # pPhase # qPhase)
                                                                      #&& pif
                                                                        (pPhase #== pconstant phaseCek)
                                                                        (pCpu #<= qCpu #&& pMem #<= qMem)
                                                                        (qCpu #== pCpu #&& qMem #== pMem)
                                                                      #&& phashWorkWitness # pPhase # pPc # (pasByteStr # workWitnessCborD) #== pWork
                                                              )
            _ -> \_ -> error "pfieldsN 14 binds fourteen fields"
        _ -> \_ -> error "pfieldsN 14 binds fourteen fields"
    _ -> \_ -> error "pfieldsN 2 binds two fields"
