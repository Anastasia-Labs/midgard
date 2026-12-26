{-# LANGUAGE OverloadedStrings #-}

{- | Kernel probe tests for K079-vt-core across all 12 Aiken modules:

* @validation_trace_core_v1@ (27 pure/data probes);
* @validation_trace_tx_v1@ (10 transaction-context probes via 'probeWith');
* Direct D2 verification that 'pprepareSelected' and 'pcontinueWinning' reject
  duplicate same-name thread tokens (which Aiken's skeleton accepts by defect).
-}
module Kernels.ValidationTraceCore (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (isJust, isNothing)
import Kernels.ValidationTraceCoreModel
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ValidationTrace.Core
import Midgard.FaultProof.ValidationTrace.Expiry
import Midgard.FaultProof.ValidationTrace.Resolution
import Midgard.FaultProof.ValidationTrace.Yields
import Midgard.Lib.Context (txInputs, txRedeemers)
import Midgard.Lib.Data (pat, pcheck, pconstrFields, pconstrOf, pevaluated)
import Midgard.Scripts (compiled)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  Extended (..),
  Interval (..),
  LowerBound (..),
  OutputDatum (..),
  POSIXTime (..),
  PubKeyHash (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  UpperBound (..),
  dataToBuiltinData,
  fromBuiltin,
  toBuiltin,
  toData,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Ledger, evaluated)
import Testing.Probe (ProbeCase (..), Want (..), ofTransaction, probe, probeWith)
import Testing.Tx (Tx (..), adaValue, emptyTx, mintingContext, txInfo, value)

-- Helpers ---------------------------------------------------------------------

boolD :: Bool -> Data
boolD False = Constr 0 []
boolD True = Constr 1 []

boolOut :: Term s PBool -> Term s PData
boolOut b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

intOut :: Term s PInteger -> Term s PData
intOut x = pforgetData (pdata x)

bsOut :: Term s PByteString -> Term s PData
bsOut x = pforgetData (pdata x)

listOut :: Term s (PBuiltinList PData) -> Term s PData
listOut xs = plistData # xs

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str i a = pasByteStr # pat i a

int :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
int i a = pasInt # pat i a

unCs :: CurrencySymbol -> ByteString
unCs (CurrencySymbol bs) = fromBuiltin bs

unSh :: ScriptHash -> ByteString
unSh (ScriptHash bs) = fromBuiltin bs

unPkh :: PubKeyHash -> ByteString
unPkh (PubKeyHash bs) = fromBuiltin bs

expiryHeader3 :: Integer -> ByteString -> ByteString -> Data
expiryHeader3 startedAt defVkh expHash = Constr 0 [I startedAt, B defVkh, B expHash]

defaultExpiryHeader3 :: Data
defaultExpiryHeader3 = expiryHeader3 10_000 (unPkh defenderPkh) (unSh expiryHash)

stepDatum3Data :: ByteString -> Maybe Data -> Data -> Data
stepDatum3Data prover mState hdr =
  Constr 0 [B prover, maybe (Constr 1 []) (\s -> Constr 0 [s]) mState, hdr]

runPureDirect ::
  String ->
  (forall s. Term s (PBuiltinList PData :--> PData)) ->
  [ProbeCase] ->
  TestTree
runPureDirect title fn cases =
  let checkScr = compiled $ plam $ \argsD expectedD -> pcheck (fn # (pasList # argsD) #== expectedD)
      failScr = compiled $ plam $ \argsD -> pevaluated (fn # (pasList # argsD)) (pconstant @PUnit ())
      one (ProbeCase lbl args want) = testCase lbl $ case want of
        Returns expected ->
          assertBool ("expected Returns " <> show expected) (isJust (fst (evaluated checkScr [List args, expected])))
        Succeeds ->
          assertBool "expected non-failing evaluation" (isJust (fst (evaluated failScr [List args])))
        Fails ->
          assertBool "expected Fails" (isNothing (fst (evaluated failScr [List args])))
   in testGroup title (fmap one cases)

runTxDirect ::
  String ->
  (forall s. Term s (PBuiltinList PData) -> Term s (PBuiltinList PData) -> Term s PData) ->
  [(ProbeCase, Tx -> Tx)] ->
  TestTree
runTxDirect title fn cases =
  let checkScr = compiled $ plam $ \infoD argsD expectedD ->
        pcheck (fn (pconstrFields infoD) (pasList # argsD) #== expectedD)
      failScr = compiled $ plam $ \infoD argsD ->
        pevaluated (fn (pconstrFields infoD) (pasList # argsD)) (pconstant @PUnit ())
      one (ProbeCase lbl args want, mkTx) = testCase lbl $ do
        let infoD = toData (txInfo (mkTx emptyTx))
        case want of
          Returns expected ->
            assertBool ("expected Returns " <> show expected) (isJust (fst (evaluated checkScr [infoD, List args, expected])))
          Succeeds ->
            assertBool "expected non-failing evaluation" (isJust (fst (evaluated failScr [infoD, List args])))
          Fails ->
            assertBool "expected Fails" (isNothing (fst (evaluated failScr [infoD, List args])))
   in testGroup title (fmap one cases)

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "K079 validation-trace core"
    [ pureProbes ledger
    , txProbes ledger
    , d2SiblingUniquenessTests
    ]

-- 1. Pure/data probes (validation_trace_core_v1) ------------------------------

pureProbes :: Ledger -> TestTree
pureProbes ledger =
  testGroup
    "validation_trace_core_v1"
    [ probe
        ledger
        "validation_trace_core_v1.machine_state_is_well_formed.mint"
        (plam $ \a -> boolOut (pmachineStateIsWellFormed # pat 0 a))
        machineStateWellFormedCases
    , probe
        ledger
        "validation_trace_core_v1.encode_machine_state.mint"
        (plam $ \a -> bsOut (pencodeMachineState # pat 0 a))
        encodeMachineStateCases
    , probe
        ledger
        "validation_trace_core_v1.hash_machine_state.mint"
        (plam $ \a -> bsOut (phashMachineState # pat 0 a))
        hashMachineStateCases
    , probe
        ledger
        "validation_trace_core_v1.hash_work_witness.mint"
        (plam $ \a -> bsOut (phashWorkWitness # pconstrTag (pat 0 a) # int 1 a # str 2 a))
        hashWorkWitnessCases
    , probe
        ledger
        "validation_trace_core_v1.hash_rejection_code.mint"
        (plam $ \a -> bsOut (phashRejectionCode (pat 0 a)))
        hashRejectionCodeCases
    , probe
        ledger
        "validation_trace_core_v1.hash_validation_context.mint"
        (plam $ \a -> bsOut (phashValidationContext (str 0 a)))
        hashValidationContextCases
    , probe
        ledger
        "validation_trace_core_v1.trace_leaf_hash.mint"
        (plam $ \a -> bsOut (ptraceLeafHash (str 0 a)))
        traceLeafHashCases
    , probe
        ledger
        "validation_trace_core_v1.trace_branch_hash.mint"
        (plam $ \a -> bsOut (ptraceBranchHash # str 0 a # str 1 a))
        traceBranchHashCases
    , probe
        ledger
        "validation_trace_core_v1.trace_depth.mint"
        (plam $ \a -> intOut (ptraceDepth # int 0 a))
        traceDepthCases
    , probe
        ledger
        "validation_trace_core_v1.verify_trace_proof_against_root.mint"
        (plam $ \a -> boolOut (pverifyTraceProofAgainstRoot # str 0 a # int 1 a # pat 2 a))
        verifyTraceProofCases
    , probe
        ledger
        "validation_trace_core_v1.case_can_open.mint"
        (plam $ \a -> boolOut (pcaseCanOpen preprodTesting # int 0 a # int 1 a))
        caseCanOpenCases
    , probe
        ledger
        "validation_trace_core_v1.next_turn.mint"
        (plam $ \a -> pnextTurn # int 0 a # int 1 a)
        nextTurnCases
    , probe
        ledger
        "validation_trace_core_v1.charge.mint"
        (plam $ \a -> intOut (pcharge # int 0 a # int 1 a # int 2 a))
        chargeCases
    , probe
        ledger
        "validation_trace_core_v1.structural_transition_is_valid.mint"
        (plam $ \a -> boolOut (pstructuralTransitionIsValid # pat 0 a # pat 1 a))
        structuralTransitionCases
    , probe
        ledger
        "validation_trace_core_v1.hash_one_step_evidence.mint"
        (plam $ \a -> bsOut (phashOneStepEvidence (pat 0 a) (pat 1 a)))
        hashOneStepEvidenceCases
    , probe
        ledger
        "validation_trace_core_v1.resolver_index.mint"
        (plam $ \a -> intOut (presolverIndex (pconstrTag (pat 0 a))))
        resolverIndexCases
    , probe
        ledger
        "validation_trace_core_v1.one_step_boundary_is_authenticated.mint"
        (plam $ \a -> boolOut (poneStepBoundaryIsAuthenticated # pat 0 a # pat 1 a))
        oneStepBoundaryCases
    , probe
        ledger
        "validation_trace_core_v1.terminal_fixed_point_winner.mint"
        (plam $ \a -> pterminalFixedPointWinner # pat 0 a # pat 1 a)
        terminalFixedPointCases
    , probe
        ledger
        "validation_trace_core_v1.prepare_resolution.mint"
        (plam $ \a -> pprepareResolution # pat 0 a # pat 1 a)
        prepareResolutionCases
    , probe
        ledger
        "validation_trace_core_v1.resolution_state_is_well_formed.mint"
        (plam $ \a -> boolOut (presolutionStateIsWellFormed # pat 0 a))
        resolutionStateWellFormedCases
    , probe
        ledger
        "validation_trace_core_v1.prepare_semantic_resolution.mint"
        (plam $ \a -> pprepareSemanticResolution # pat 0 a # pat 1 a # pat 2 a)
        prepareSemanticResolutionCases
    , probe
        ledger
        "validation_trace_core_v1.prepared_resolution_is_well_formed.mint"
        (plam $ \a -> boolOut (ppreparedResolutionIsWellFormed # pat 0 a))
        preparedResolutionWellFormedCases
    , probe
        ledger
        "validation_trace_core_v1.winning_resolution.mint"
        (plam $ \_ -> pwinningResolution)
        [ProbeCase "cost: winning_resolution" [] (Returns (Constr 0 [I 1]))]
    , probe
        ledger
        "validation_trace_core_v1.winning_resolution_is_well_formed.mint"
        (plam $ \a -> boolOut (pwinningResolutionIsWellFormed (pat 0 a)))
        [ ProbeCase "cost: version 1" [Constr 0 [I 1]] (Returns (boolD True))
        , ProbeCase "version 0" [Constr 0 [I 0]] (Returns (boolD False))
        , ProbeCase "version 2" [Constr 0 [I 2]] (Returns (boolD False))
        ]
    , probe
        ledger
        "validation_trace_core_v1.middle_role.mint"
        (plam $ \a -> bsOut (pmiddleRole # int 0 a))
        middleRoleCases
    , probe
        ledger
        "validation_trace_core_v1.middle_stage.mint"
        (plam $ \a -> intOut (pmiddleStage # int 0 a))
        middleStageCases
    , runPureDirect
        "validation_trace_core_v1.thread_header_of (Plutarch 3-field StepDatum)"
        (plam $ \a -> pthreadHeaderOf # pat 0 a)
        threadHeaderOfCases
    ]

-- Cases for pure probes -------------------------------------------------------

machineStateWellFormedCases :: [ProbeCase]
machineStateWellFormedCases =
  [ ProbeCase "cost: valid fixture Pending" [stateToData fixtureState] (Returns (boolD True))
  , ProbeCase "valid Terminal Accepted" [stateToData terminalAcceptedState] (Returns (boolD True))
  , ProbeCase "valid Terminal Rejected" [stateToData terminalRejectedState] (Returns (boolD True))
  , ProbeCase "pc at 0" [stateToData fixtureState {msPc = 0}] (Returns (boolD True))
  , ProbeCase "pc at max" [stateToData fixtureState {msPc = maxMachineStepCount}] (Returns (boolD True))
  , ProbeCase "wrong version 2" [stateToData fixtureState {msVersion = 2}] (Returns (boolD False))
  , ProbeCase "short event_key_hash" [stateToData fixtureState {msEventKeyHash = "\x00"}] (Returns (boolD False))
  , ProbeCase "short transaction_id" [stateToData fixtureState {msTxId = BS.replicate 31 0x02}] (Returns (boolD False))
  , ProbeCase "long transaction_commitment" [stateToData fixtureState {msTxCommitment = BS.replicate 33 0x03}] (Returns (boolD False))
  , ProbeCase "short validation_context_hash" [stateToData fixtureState {msValContextHash = BS.replicate 31 0x04}] (Returns (boolD False))
  , ProbeCase "short prior_ledger_root" [stateToData fixtureState {msPriorLedgerRoot = BS.replicate 31 0x05}] (Returns (boolD False))
  , ProbeCase "short work_root" [stateToData fixtureState {msWorkRoot = BS.replicate 31 0x06}] (Returns (boolD False))
  , ProbeCase "negative pc" [stateToData fixtureState {msPc = -1}] (Returns (boolD False))
  , ProbeCase "pc above max" [stateToData fixtureState {msPc = maxMachineStepCount + 1}] (Returns (boolD False))
  , ProbeCase "negative cpu" [stateToData fixtureState {msCpu = -1}] (Returns (boolD False))
  , ProbeCase "negative memory" [stateToData fixtureState {msMem = -1}] (Returns (boolD False))
  , ProbeCase "Pending with non-zero rejection hash" [stateToData fixtureState {msRejectionCodeHash = bytes32 0x01}] (Returns (boolD False))
  , ProbeCase "Accepted with non-zero rejection hash" [stateToData terminalAcceptedState {msRejectionCodeHash = bytes32 0x01}] (Returns (boolD False))
  , ProbeCase "Rejected with zero rejection hash" [stateToData terminalRejectedState {msRejectionCodeHash = zero32}] (Returns (boolD False))
  , ProbeCase "Rejected with 31B rejection hash" [stateToData terminalRejectedState {msRejectionCodeHash = BS.replicate 31 0x77}] (Returns (boolD False))
  ]

encodeMachineStateCases :: [ProbeCase]
encodeMachineStateCases =
  let bigBudget = fixtureState {msPc = maxMachineStepCount, msCpu = 9_999_999_999, msMem = 888_888_888}
   in [ ProbeCase "cost: Aiken golden fixture" [stateToData fixtureState] (Returns (B goldenStateCbor))
      , ProbeCase "Terminal Rejected" [stateToData terminalRejectedState] (Returns (B (modelEncodeMachineState terminalRejectedState)))
      , ProbeCase "cost: max pc and large budget" [stateToData bigBudget] (Returns (B (modelEncodeMachineState bigBudget)))
      , ProbeCase "wrong version fails" [stateToData fixtureState {msVersion = 2}] Fails
      , ProbeCase "negative pc fails" [stateToData fixtureState {msPc = -1}] Fails
      , ProbeCase "pc above max fails" [stateToData fixtureState {msPc = maxMachineStepCount + 1}] Fails
      , ProbeCase "negative cpu fails" [stateToData fixtureState {msCpu = -1}] Fails
      , ProbeCase "negative mem fails" [stateToData fixtureState {msMem = -1}] Fails
      , ProbeCase "Rejected with zero rej hash fails" [stateToData terminalRejectedState {msRejectionCodeHash = zero32}] Fails
      , ProbeCase "short event_key_hash fails" [stateToData fixtureState {msEventKeyHash = BS.replicate 31 0x01}] Fails
      , ProbeCase "short work_root fails" [stateToData fixtureState {msWorkRoot = BS.replicate 31 0x06}] Fails
      ]

hashMachineStateCases :: [ProbeCase]
hashMachineStateCases =
  [ ProbeCase "cost: Aiken golden fixture" [stateToData fixtureState] (Returns (B goldenStateHash))
  , ProbeCase "Terminal Accepted" [stateToData terminalAcceptedState] (Returns (B (modelHashMachineState terminalAcceptedState)))
  , ProbeCase "Terminal Rejected" [stateToData terminalRejectedState] (Returns (B (modelHashMachineState terminalRejectedState)))
  , ProbeCase "malformed state fails" [stateToData fixtureState {msWorkRoot = "\x00"}] Fails
  ]

hashWorkWitnessCases :: [ProbeCase]
hashWorkWitnessCases =
  [ ProbeCase "cost: Aiken Cek golden" [Constr 11 [], I 17, B (fromHex "820142abcd")] (Returns (B goldenWorkWitnessHash))
  , ProbeCase "cost: Aiken 200B chunked golden" [Constr 0 [], I 0, B goldenLongWorkWitnessBytes] (Returns (B goldenLongWorkWitnessHash))
  , ProbeCase "Terminal at max pc" [Constr 13 [], I maxMachineStepCount, B ""] (Returns (B (modelHashWorkWitness 13 maxMachineStepCount "")))
  , ProbeCase "negative pc fails" [Constr 0 [], I (-1), B ""] Fails
  , ProbeCase "pc above max fails" [Constr 0 [], I (maxMachineStepCount + 1), B ""] Fails
  ]

hashRejectionCodeCases :: [ProbeCase]
hashRejectionCodeCases =
  let r0 = Constr 2 [] -- EmptyInputs
      r1 = Constr 1 [I 2, I 5] -- FieldItemWidthIllegal
      r2 = Constr 45 [I 0] -- OutputBelowMinAda
   in [ ProbeCase "cost: EmptyInputs" [r0] (Returns (B (modelHashRejectionCode r0)))
      , ProbeCase "FieldItemWidthIllegal(2,5)" [r1] (Returns (B (modelHashRejectionCode r1)))
      , ProbeCase "OutputBelowMinAda(0)" [r2] (Returns (B (modelHashRejectionCode r2)))
      ]

hashValidationContextCases :: [ProbeCase]
hashValidationContextCases =
  [ ProbeCase "cost: Aiken golden" [B goldenValidationContextCbor] (Returns (B goldenValidationContextHash))
  , ProbeCase "empty context" [B ""] (Returns (B (modelHashValidationContext "")))
  ]

traceLeafHashCases :: [ProbeCase]
traceLeafHashCases =
  [ ProbeCase "cost: golden state hash" [B goldenStateHash] (Returns (B (modelTraceLeafHash goldenStateHash)))
  , ProbeCase "short bytes allowed by trace_leaf_hash" [B "\x01\x02"] (Returns (B (modelTraceLeafHash "\x01\x02")))
  ]

traceBranchHashCases :: [ProbeCase]
traceBranchHashCases =
  let l = modelTraceLeafHash goldenStateHash
      r = modelTraceLeafHash goldenSecondStateHash
   in [ ProbeCase "cost: Aiken golden pair" [B l, B r] (Returns (B goldenTraceRoot))
      , ProbeCase "short left fails" [B (BS.replicate 31 0x01), B r] Fails
      , ProbeCase "long right fails" [B l, B (BS.replicate 33 0x02)] Fails
      ]

traceDepthCases :: [ProbeCase]
traceDepthCases =
  [ ProbeCase "step_count 0" [I 0] (Returns (I 0))
  , ProbeCase "step_count 1" [I 1] (Returns (I 1))
  , ProbeCase "step_count 2" [I 2] (Returns (I 2))
  , ProbeCase "step_count 3" [I 3] (Returns (I 2))
  , ProbeCase "cost: step_count 4" [I 4] (Returns (I 3))
  , ProbeCase "step_count 7" [I 7] (Returns (I 3))
  , ProbeCase "step_count 8" [I 8] (Returns (I 4))
  , ProbeCase "cost: max step_count" [I maxMachineStepCount] (Returns (I 32))
  , ProbeCase "negative step_count" [I (-5)] (Returns (I 0))
  ]

verifyTraceProofCases :: [ProbeCase]
verifyTraceProofCases =
  let l0 = modelTraceLeafHash goldenStateHash
      l1 = modelTraceLeafHash goldenSecondStateHash
      -- Depth-3 tree over 5 states (step_count = 4, 8 padded leaves)
      s :: Integer -> ByteString
      s i = bytes32 (fromIntegral (0x10 + i))
      lf :: Integer -> ByteString
      lf i = modelTraceLeafHash (s i)
      b01 = modelTraceBranchHash (lf 0) (lf 1)
      b23 = modelTraceBranchHash (lf 2) (lf 3)
      b45 = modelTraceBranchHash (lf 4) (lf 5)
      b67 = modelTraceBranchHash (lf 6) (lf 7)
      b03 = modelTraceBranchHash b01 b23
      b47 = modelTraceBranchHash b45 b67
      root4 = modelTraceBranchHash b03 b47
   in [ ProbeCase "cost: Aiken 2-state index 0" [B goldenTraceRoot, I 1, traceProofData 0 goldenStateHash [l1]] (Returns (boolD True))
      , ProbeCase "Aiken 2-state index 1" [B goldenTraceRoot, I 1, traceProofData 1 goldenSecondStateHash [l0]] (Returns (boolD True))
      , ProbeCase "cost: 5-state depth-3 index 2" [B root4, I 4, traceProofData 2 (s 2) [lf 3, b01, b47]] (Returns (boolD True))
      , ProbeCase "5-state depth-3 index 4" [B root4, I 4, traceProofData 4 (s 4) [lf 5, b67, b03]] (Returns (boolD True))
      , ProbeCase "wrong state_hash -> False" [B goldenTraceRoot, I 1, traceProofData 0 goldenSecondStateHash [l1]] (Returns (boolD False))
      , ProbeCase "empty siblings -> False" [B goldenTraceRoot, I 1, traceProofData 0 goldenStateHash []] (Returns (boolD False))
      , ProbeCase "malformed short sibling at wrong depth -> False (not fail)" [B root4, I 4, traceProofData 0 (s 0) ["\x00"]] (Returns (boolD False))
      , ProbeCase "step_count 0 -> False" [B goldenTraceRoot, I 0, traceProofData 0 goldenStateHash []] (Returns (boolD False))
      , ProbeCase "step_count > max -> False" [B goldenTraceRoot, I (maxMachineStepCount + 1), traceProofData 0 goldenStateHash []] (Returns (boolD False))
      , ProbeCase "negative state_index -> False" [B goldenTraceRoot, I 1, traceProofData (-1) goldenStateHash [l1]] (Returns (boolD False))
      , ProbeCase "state_index > step_count -> False" [B goldenTraceRoot, I 1, traceProofData 2 goldenStateHash [l1]] (Returns (boolD False))
      , ProbeCase "short root -> False" [B (BS.replicate 31 0xaa), I 1, traceProofData 0 goldenStateHash [l1]] (Returns (boolD False))
      , ProbeCase "short state_hash -> False" [B goldenTraceRoot, I 1, traceProofData 0 (BS.replicate 31 0xaa) [l1]] (Returns (boolD False))
      , ProbeCase "malformed 31B sibling at exact depth fails" [B goldenTraceRoot, I 1, traceProofData 0 goldenStateHash [BS.replicate 31 0xbb]] Fails
      ]

caseCanOpenCases :: [ProbeCase]
caseCanOpenCases =
  let w = caseOpenWindowMilliseconds preprodTesting
   in [ ProbeCase "cost: exact boundary" [I (1_000 + w), I 1_000] (Returns (boolD True))
      , ProbeCase "one ms past window" [I (1_000 + w + 1), I 1_000] (Returns (boolD False))
      , ProbeCase "before block_end" [I 500, I 1_000] (Returns (boolD True))
      ]

nextTurnCases :: [ProbeCase]
nextTurnCases =
  [ ProbeCase "cost: adjacent -> ReadyForOneStep" [I 7, I 8] (Returns (modelNextTurn 7 8))
  , ProbeCase "cost: even interval 0..4" [I 0, I 4] (Returns (modelNextTurn 0 4))
  , ProbeCase "odd interval 0..5" [I 0, I 5] (Returns (modelNextTurn 0 5))
  , ProbeCase "wide interval 100..1000" [I 100, I 1000] (Returns (modelNextTurn 100 1000))
  ]

chargeCases :: [ProbeCase]
chargeCases =
  [ ProbeCase "cost: elapsed within clock" [I 1_000, I 200, I 450] (Returns (I 750))
  , ProbeCase "lower == start (zero elapsed)" [I 1_000, I 200, I 200] (Returns (I 1_000))
  , ProbeCase "lower < start (never credits clock)" [I 1_000, I 200, I 50] (Returns (I 1_000))
  , ProbeCase "exact clock exhaustion -> 0" [I 1_000, I 200, I 1_200] (Returns (I 0))
  , ProbeCase "exceeds clock by 1 fails" [I 1_000, I 200, I 1_201] Fails
  ]

structuralTransitionCases :: [ProbeCase]
structuralTransitionCases =
  let w = "\x80"
      mkEdge preP postP =
        let pre = runningState preP 6 w
            post = pre {msPhase = postP, msPc = 7, msWorkRoot = bytes32 0x99}
         in (pre, post)
      (preCD, postCB) = mkEdge 0 1
      (preCB, postSL) = mkEdge 1 2
      (preSL, postIS) = mkEdge 2 3
      (prePA, postNS) = mkEdge 5 9
      (preNS, postPA) = mkEdge 9 5
      (preCek, postCekUp) =
        let pre = runningState 11 10 w
            post = pre {msPc = 11, msWorkRoot = bytes32 0x99, msCpu = 250, msMem = 90}
         in (pre, post)
      (preCekV, postVM1) = mkEdge 11 12
      (preVM, postVM2) = mkEdge 12 12
      preToTerm = runningState 12 10 w
      postAcc = preToTerm {msPhase = 13, msPc = 11, msWorkRoot = bytes32 0x99, msVerdict = 1}
      postRej = preToTerm {msPhase = 13, msPc = 11, msWorkRoot = bytes32 0x99, msVerdict = 2, msRejectionCodeHash = bytes32 0x77}
   in [ ProbeCase "cost: CanonicalDecode -> CompactBinding" [stateToData preCD, oneStepWitnessData w postCB] (Returns (boolD True))
      , ProbeCase "CompactBinding -> StaticLedgerRules" [stateToData preCB, oneStepWitnessData w postSL] (Returns (boolD True))
      , ProbeCase "StaticLedgerRules -> InputSets" [stateToData preSL, oneStepWitnessData w postIS] (Returns (boolD True))
      , ProbeCase "PhaseANativeScripts -> NativeScripts" [stateToData prePA, oneStepWitnessData w postNS] (Returns (boolD True))
      , ProbeCase "NativeScripts -> PhaseANativeScripts" [stateToData preNS, oneStepWitnessData w postPA] (Returns (boolD True))
      , ProbeCase "cost: Cek budget increase self-loop" [stateToData preCek, oneStepWitnessData w postCekUp] (Returns (boolD True))
      , ProbeCase "Cek -> ValueAndMint" [stateToData preCekV, oneStepWitnessData w postVM1] (Returns (boolD True))
      , ProbeCase "ValueAndMint self-loop" [stateToData preVM, oneStepWitnessData w postVM2] (Returns (boolD True))
      , ProbeCase "cost: ValueAndMint -> Terminal Accepted" [stateToData preToTerm, oneStepWitnessData w postAcc] (Returns (boolD True))
      , ProbeCase "ValueAndMint -> Terminal Rejected" [stateToData preToTerm, oneStepWitnessData w postRej] (Returns (boolD True))
      , -- Rejecting cases
        ProbeCase "malformed pre -> False" [stateToData preCD {msVersion = 2}, oneStepWitnessData w postCB] (Returns (boolD False))
      , ProbeCase "malformed post -> False" [stateToData preCD, oneStepWitnessData w postCB {msWorkRoot = "\x00"}] (Returns (boolD False))
      , ProbeCase "pre verdict Accepted -> False" [stateToData preCD {msVerdict = 1}, oneStepWitnessData w postCB] (Returns (boolD False))
      , ProbeCase "wrong work_witness_cbor -> False" [stateToData preCD, oneStepWitnessData "\x81" postCB] (Returns (boolD False))
      , ProbeCase "post pc not pre+1 -> False" [stateToData preCD, oneStepWitnessData w postCB {msPc = 8}] (Returns (boolD False))
      , ProbeCase "changed event_key_hash -> False" [stateToData preCD, oneStepWitnessData w postCB {msEventKeyHash = bytes32 0x01}] (Returns (boolD False))
      , ProbeCase "changed transaction_id -> False" [stateToData preCD, oneStepWitnessData w postCB {msTxId = bytes32 0x01}] (Returns (boolD False))
      , ProbeCase "changed transaction_commitment -> False" [stateToData preCD, oneStepWitnessData w postCB {msTxCommitment = bytes32 0x01}] (Returns (boolD False))
      , ProbeCase "changed validation_context_hash -> False" [stateToData preCD, oneStepWitnessData w postCB {msValContextHash = bytes32 0x01}] (Returns (boolD False))
      , ProbeCase "changed source_kind -> False" [stateToData preCD, oneStepWitnessData w postCB {msSourceKind = 1}] (Returns (boolD False))
      , ProbeCase "changed prior_ledger_root -> False" [stateToData preCD, oneStepWitnessData w postCB {msPriorLedgerRoot = bytes32 0x01}] (Returns (boolD False))
      , ProbeCase "CompactBinding self-loop refused -> False" [stateToData preCB, oneStepWitnessData w postSL {msPhase = 1}] (Returns (boolD False))
      , ProbeCase "CompactBinding jump to InputSets -> False" [stateToData preCB, oneStepWitnessData w postSL {msPhase = 3}] (Returns (boolD False))
      , ProbeCase "Terminal -> Terminal refused -> False" [stateToData (runningState 13 6 w), oneStepWitnessData w postAcc] (Returns (boolD False))
      , ProbeCase "Terminal with Pending verdict -> False" [stateToData preToTerm, oneStepWitnessData w postAcc {msVerdict = 0}] (Returns (boolD False))
      , ProbeCase "non-Terminal with Accepted verdict -> False" [stateToData preCD, oneStepWitnessData w postCB {msVerdict = 1}] (Returns (boolD False))
      , ProbeCase "non-Cek cpu changed -> False" [stateToData preCD, oneStepWitnessData w postCB {msCpu = 101}] (Returns (boolD False))
      , ProbeCase "non-Cek mem changed -> False" [stateToData preCD, oneStepWitnessData w postCB {msMem = 51}] (Returns (boolD False))
      , ProbeCase "Cek cpu decreased -> False" [stateToData preCek, oneStepWitnessData w postCekUp {msCpu = 99}] (Returns (boolD False))
      , ProbeCase "Cek mem decreased -> False" [stateToData preCek, oneStepWitnessData w postCekUp {msMem = 49}] (Returns (boolD False))
      ]

hashOneStepEvidenceCases :: [ProbeCase]
hashOneStepEvidenceCases =
  let tr = oneStepWitnessData "\x80" (runningState 7 7 "\x81")
      aux = Constr 0 []
      aux2 = Constr 3 [I 1, B (bytes28 0xab)]
   in [ ProbeCase "cost: transition + empty aux" [tr, aux] (Returns (B (modelHashOneStepEvidence tr aux)))
      , ProbeCase "transition + non-empty aux" [tr, aux2] (Returns (B (modelHashOneStepEvidence tr aux2)))
      ]

resolverIndexCases :: [ProbeCase]
resolverIndexCases =
  [ProbeCase (if i == 0 then "cost: phase 0" else "phase " <> show i) [Constr i []] (Returns (I i)) | i <- [0 .. 12]]
    <> [ProbeCase "cost: Terminal -> -1" [Constr 13 []] (Returns (I (-1)))]

oneStepBoundaryCases :: [ProbeCase]
oneStepBoundaryCases =
  let pre = runningState 12 1 "\x80"
      hPre = modelHashMachineState pre
      readyD = caseThreadData 1 0 1 hPre (bytes32 0x11) (bytes32 0x22) (Constr 2 [])
   in [ ProbeCase "cost: valid ReadyForOneStep boundary" [readyD, stateToData pre] (Returns (boolD True))
      , ProbeCase "wrong thread version -> False" [caseThreadData 2 0 1 hPre (bytes32 0x11) (bytes32 0x22) (Constr 2 []), stateToData pre] (Returns (boolD False))
      , ProbeCase "still bisecting -> False" [caseThreadData 1 0 1 hPre (bytes32 0x11) (bytes32 0x22) (Constr 0 [I 0]), stateToData pre] (Returns (boolD False))
      , ProbeCase "non-adjacent high != low+1 -> False" [caseThreadData 1 0 2 hPre (bytes32 0x11) (bytes32 0x22) (Constr 2 []), stateToData pre] (Returns (boolD False))
      , ProbeCase "Terminal pre-state -> False" [caseThreadData 1 0 1 (modelHashMachineState terminalAcceptedState) (bytes32 0x11) (bytes32 0x22) (Constr 2 []), stateToData terminalAcceptedState] (Returns (boolD False))
      , ProbeCase "malformed pre-state -> False (not fail)" [readyD, stateToData pre {msWorkRoot = "\x00"}] (Returns (boolD False))
      , ProbeCase "wrong agreed_low_hash -> False" [caseThreadData 1 0 1 (bytes32 0x99) (bytes32 0x11) (bytes32 0x22) (Constr 2 []), stateToData pre] (Returns (boolD False))
      ]

terminalFixedPointCases :: [ProbeCase]
terminalFixedPointCases =
  let term = terminalAcceptedState
      hTerm = modelHashMachineState term
      running = runningState 12 1 "\x80"
      hRun = modelHashMachineState running
   in [ ProbeCase "cost: defender repeats -> DefenderWins" [caseThreadData 1 0 1 hTerm hTerm (bytes32 0x22) (Constr 2 []), stateToData term] (Returns (Constr 0 []))
      , ProbeCase "challenger repeats -> ChallengerWins" [caseThreadData 1 0 1 hTerm (bytes32 0x11) hTerm (Constr 2 []), stateToData term] (Returns (Constr 1 []))
      , ProbeCase "neither repeats -> NeitherClaimValid" [caseThreadData 1 0 1 hTerm (bytes32 0x11) (bytes32 0x22) (Constr 2 []), stateToData term] (Returns (Constr 2 []))
      , ProbeCase "both repeat -> DefenderWins" [caseThreadData 1 0 1 hTerm hTerm hTerm (Constr 2 []), stateToData term] (Returns (Constr 0 []))
      , ProbeCase "wrong terminal state hash fails" [caseThreadData 1 0 1 hTerm hTerm (bytes32 0x22) (Constr 2 []), stateToData term {msWorkRoot = bytes32 0x42}] Fails
      , ProbeCase "running state fails" [caseThreadData 1 0 1 hRun hRun hRun (Constr 2 []), stateToData running] Fails
      , ProbeCase "malformed terminal state fails" [caseThreadData 1 0 1 hTerm hTerm hTerm (Constr 2 []), stateToData term {msWorkRoot = "\x00"}] Fails
      , ProbeCase "bisecting turn fails" [caseThreadData 1 0 1 hTerm hTerm (bytes32 0x22) (Constr 0 [I 0]), stateToData term] Fails
      , ProbeCase "wrong version fails" [caseThreadData 2 0 1 hTerm hTerm (bytes32 0x22) (Constr 2 []), stateToData term] Fails
      , ProbeCase "non-adjacent boundary fails" [caseThreadData 1 0 2 hTerm hTerm (bytes32 0x22) (Constr 2 []), stateToData term] Fails
      ]

prepareResolutionCases :: [ProbeCase]
prepareResolutionCases =
  let pre = runningState 6 5 "\x80"
      hPre = modelHashMachineState pre
      opH = bytes32 0x11
      chH = bytes32 0x22
      dispute = caseThreadData 1 5 6 hPre opH chH (Constr 2 [])
   in [ ProbeCase "cost: valid prepare" [dispute, stateToData pre] (Returns (resolutionStateData 1 pre opH chH))
      , ProbeCase "unauthenticated fails" [caseThreadData 1 5 6 (bytes32 0x99) opH chH (Constr 2 []), stateToData pre] Fails
      , ProbeCase "Terminal pre-state fails" [caseThreadData 1 5 6 (modelHashMachineState terminalAcceptedState) opH chH (Constr 2 []), stateToData terminalAcceptedState] Fails
      ]

resolutionStateWellFormedCases :: [ProbeCase]
resolutionStateWellFormedCases =
  let pre = runningState 6 5 "\x80"
      opH = bytes32 0x11
      chH = bytes32 0x22
   in [ ProbeCase "cost: valid resolution state" [resolutionStateData 1 pre opH chH] (Returns (boolD True))
      , ProbeCase "wrong version -> False" [resolutionStateData 2 pre opH chH] (Returns (boolD False))
      , ProbeCase "malformed pre -> False" [resolutionStateData 1 pre {msWorkRoot = "\x00"} opH chH] (Returns (boolD False))
      , ProbeCase "Terminal pre -> False" [resolutionStateData 1 terminalAcceptedState opH chH] (Returns (boolD False))
      , ProbeCase "short op hash -> False" [resolutionStateData 1 pre (BS.replicate 31 0x11) chH] (Returns (boolD False))
      , ProbeCase "short chal hash -> False" [resolutionStateData 1 pre opH (BS.replicate 31 0x22)] (Returns (boolD False))
      , ProbeCase "equal op and chal hash -> False" [resolutionStateData 1 pre opH opH] (Returns (boolD False))
      ]

prepareSemanticResolutionCases :: [ProbeCase]
prepareSemanticResolutionCases =
  let w = "\x80"
      pre = runningState 6 6 w
      post = pre {msPhase = 7, msPc = 7, msWorkRoot = bytes32 0x88}
      tr = oneStepWitnessData w post
      aux = Constr 0 []
      opH = bytes32 0x11
      chH = modelHashMachineState post
      res = resolutionStateData 1 pre opH chH
      expected = preparedResolutionData 1 res (modelHashOneStepEvidence tr aux)
   in [ ProbeCase "cost: valid prepare_semantic_resolution" [res, tr, aux] (Returns expected)
      , ProbeCase "malformed resolution state fails" [resolutionStateData 2 pre opH chH, tr, aux] Fails
      , ProbeCase "wrong challenger successor hash fails" [resolutionStateData 1 pre opH (bytes32 0x99), tr, aux] Fails
      , ProbeCase "invalid structural transition fails" [res, oneStepWitnessData "\x81" post, aux] Fails
      ]

preparedResolutionWellFormedCases :: [ProbeCase]
preparedResolutionWellFormedCases =
  let pre = runningState 6 5 "\x80"
      res = resolutionStateData 1 pre (bytes32 0x11) (bytes32 0x22)
   in [ ProbeCase "cost: valid prepared resolution" [preparedResolutionData 1 res (bytes32 0x33)] (Returns (boolD True))
      , ProbeCase "wrong version -> False" [preparedResolutionData 2 res (bytes32 0x33)] (Returns (boolD False))
      , ProbeCase "invalid inner resolution -> False" [preparedResolutionData 1 (resolutionStateData 1 pre (bytes32 0x11) (bytes32 0x11)) (bytes32 0x33)] (Returns (boolD False))
      , ProbeCase "short evidence hash -> False" [preparedResolutionData 1 res (BS.replicate 31 0x33)] (Returns (boolD False))
      ]

middleRoleCases :: [ProbeCase]
middleRoleCases =
  let roles =
        [ "V1VtSsStage2AdvanceYield"
        , "V1VtSsStage3ReplayYield"
        , "V1VtSsStage3FinishYield"
        , "V1VtSsStage4BeginYield"
        , "V1VtSsStage4FinishYield"
        , "V1VtSsStage6BeginPolicyYield"
        , "V1VtSsStage6FoldAssetYield"
        , "V1VtSsStage6FinishYield"
        ]
   in [ProbeCase (if i == 0 then "cost: index 0" else "index " <> show i) [I i] (Returns (B r)) | (i, r) <- zip [0 ..] roles]
        <> [ ProbeCase "negative index fails" [I (-1)] Fails
           , ProbeCase "index 8 fails" [I 8] Fails
           ]

middleStageCases :: [ProbeCase]
middleStageCases =
  let stages = [2, 3, 3, 4, 4, 6, 6, 6] :: [Integer]
   in [ProbeCase (if i == 0 then "cost: index 0" else "index " <> show i) [I i] (Returns (I s)) | (i, s) <- zip [0 ..] stages]
        <> [ ProbeCase "negative index fails" [I (-1)] Fails
           , ProbeCase "index 8 fails" [I 8] Fails
           ]

threadHeaderOfCases :: [ProbeCase]
threadHeaderOfCases =
  let hdr3 = expiryHeader3 12345 (unPkh defenderPkh) (unSh expiryHash)
      stateArbitrary = Constr 0 [I 1]
      validDatum = stepDatum3Data (unPkh proverPkh) (Just stateArbitrary) hdr3
   in [ ProbeCase "cost: valid 3-field step datum with arbitrary state" [validDatum] (Returns hdr3)
      , ProbeCase "valid 3-field step datum with None state" [stepDatum3Data (unPkh proverPkh) Nothing hdr3] (Returns hdr3)
      , ProbeCase "legacy 2-field step datum fails" [stepDatumData (unPkh proverPkh) (Just stateArbitrary)] Fails
      , ProbeCase "4-field step datum fails" [Constr 0 [B (unPkh proverPkh), Constr 0 [stateArbitrary], hdr3, I 0]] Fails
      ]

-- 2. Transaction-context probes (validation_trace_tx_v1) ----------------------

txProbes :: Ledger -> TestTree
txProbes ledger =
  testGroup
    "validation_trace_tx_v1"
    [ runTxDirect
        "validation_trace_tx_v1.prepare_selected (Plutarch 3-field StepDatum)"
        ( \info a ->
            boolOut $
              pprepareSelected
                preprodTesting
                (pconstrTag (pat 0 a))
                (pasList # pat 1 a)
                (str 2 a)
                (pat 3 a)
                (pat 4 a)
                (pat 5 a)
                info
        )
        prepareSelectedCases
    , runTxDirect
        "validation_trace_tx_v1.continue_winning (Plutarch 3-field StepDatum)"
        ( \info a ->
            boolOut $
              pcontinueWinning
                preprodTesting
                (pconstrTag (pat 0 a))
                (str 1 a)
                (str 2 a)
                (pat 3 a)
                (int 4 a)
                (int 5 a)
                (pat 6 a)
                (pat 7 a)
                (\pre -> pasInt # pat 8 (pconstrFields pre) #== int 8 a)
                (pat 9 a)
                info
        )
        continueWinningCases
    , probeWith
        ledger
        "validation_trace_tx_v1.require_semantic_yield_v1.mint"
        ( ofTransaction $ \info a ->
            bsOut (prequireSemanticYieldV1 info (str 0 a) (str 1 a) (int 2 a))
        )
        requireSemanticYieldCases
    , probeWith
        ledger
        "validation_trace_tx_v1.require_semantic_yields_v1.mint"
        ( ofTransaction $ \info a ->
            boolOut (prequireSemanticYieldsV1 info (str 0 a) (pasList # pat 1 a) (pasList # pat 2 a))
        )
        requireSemanticYieldsCases
    , probeWith
        ledger
        "validation_trace_tx_v1.unique_semantic_dispatch_v1.mint"
        ( ofTransaction $ \info a ->
            puniqueSemanticDispatchV1 (pasList # pat 0 a) info $ \st tr ex ->
              pconstrOf 0 [st, tr, listOut ex]
        )
        uniqueSemanticDispatchCases
    , probeWith
        ledger
        "validation_trace_tx_v1.middle_dispatch.mint"
        ( ofTransaction $ \info a ->
            pmiddleDispatch (pasList # pat 0 a) info (int 1 a) (int 2 a) $ \pre tr fs ->
              pconstrOf 0 [pre, tr, listOut fs]
        )
        middleDispatchCases
    , probeWith
        ledger
        "validation_trace_tx_v1.unique_phase_a_dispatch.mint"
        ( ofTransaction $ \info a ->
            puniquePhaseADispatch (str 0 a) (pasList # pat txInputs info) (pasMap # pat txRedeemers info) $ \dat red ref ->
              pconstrOf 0 [dat, red, ref]
        )
        uniquePhaseADispatchCases
    , probeWith
        ledger
        "validation_trace_tx_v1.unique_asset_fold_dispatch.mint"
        ( ofTransaction $ \info a ->
            puniqueAssetFoldDispatch (str 0 a) (str 1 a) (str 2 a) (pasList # pat txInputs info) (pasMap # pat txRedeemers info) $ \h claim ->
              pconstrOf 0 [bsOut h, claim]
        )
        uniqueAssetFoldDispatchCases
    , probeWith
        ledger
        "validation_trace_tx_v1.holder_releases_to_expiry.mint"
        ( ofTransaction $ \info a ->
            boolOut (pholderReleasesToExpiry # str 0 a # str 1 a # pat 2 a # info)
        )
        holderReleasesCases
    , runTxDirect
        "validation_trace_tx_v1.holder_releases_to_expiry_from_datum (Plutarch 3-field StepDatum)"
        ( \info a ->
            boolOut (pholderReleasesToExpiryFromDatum # str 0 a # pat 1 a # pat 2 a # info)
        )
        holderReleasesFromDatumCases
    , runTxDirect
        "validation_trace_tx_v1.expires (Plutarch 3-field StepDatum)"
        ( \info a ->
            boolOut (pexpires preprodTesting # str 0 a # int 1 a # info)
        )
        expiresCases
    ]

-- Cases for tx-context probes -------------------------------------------------

prepareSelectedCases :: [(ProbeCase, Tx -> Tx)]
prepareSelectedCases =
  let w = "\x80"
      pre = runningState 6 6 w
      post = pre {msPhase = 7, msPc = 7, msWorkRoot = bytes32 0x88}
      tr = oneStepWitnessData w post
      aux = Constr 0 []
      res = resolutionStateData 1 pre (bytes32 0x11) (modelHashMachineState post)
      prepared = preparedResolutionData 1 res (modelHashOneStepEvidence tr aux)
      inDatum = stepDatum3Data (unPkh proverPkh) (Just res) defaultExpiryHeader3
      outDatum = stepDatum3Data (unPkh proverPkh) (Just prepared) defaultExpiryHeader3
      mutatedHdr = expiryHeader3 10_001 (unPkh defenderPkh) (unSh expiryHash)
      resolvers = List [B (unSh resolverHash0), B (unSh resolverHash1)]
      mkTx inLov outLov outHash outDat extraIns signers txFeeVal = \tx ->
        tx
          { inputs =
              TxInInfo
                threadOutRef
                ( TxOut
                    (scriptAddress prepareHash)
                    (value inLov [(threadPolicy, threadAssetName, 1)])
                    (OutputDatum (Datum (dataToBuiltinData inDatum)))
                    Nothing
                )
                : extraIns
          , outputs =
              [ TxOut
                  (scriptAddress outHash)
                  (value outLov [(threadPolicy, threadAssetName, 1)])
                  (OutputDatum (Datum (dataToBuiltinData outDat)))
                  Nothing
              ]
          , fee = txFeeVal
          , signatories = signers
          }
      extraKeyIn = TxInInfo otherOutRef (TxOut (pubKeyAddress otherPkh) (adaValue 5_000_000) NoOutputDatum Nothing)
      argsFor phaseIdx mDat red =
        [ Constr phaseIdx []
        , resolvers
        , B (unCs threadPolicy)
        , maybe (Constr 1 []) (\d -> Constr 0 [d]) mDat
        , red
        , toData threadOutRef
        ]
      red0 = prepareSelectedRedeemerData 0 0 0 tr aux
      red1 = prepareSelectedRedeemerData 0 0 1 tr aux
   in [ ( ProbeCase "cost: route index 0, sole input pays fee" (argsFor 6 (Just inDatum) red0) (Returns (boolD True))
        , mkTx 5_000_000 4_800_000 resolverHash0 outDatum [] [proverPkh] 200_000
        )
      , ( ProbeCase "sole input caps fee deduction at maxDisputeMoveFeeLovelace" (argsFor 6 (Just inDatum) red0) (Returns (boolD True))
        , mkTx 5_000_000 (5_000_000 - preprodTesting.maxDisputeMoveFeeLovelace) resolverHash0 outDatum [] [proverPkh] (preprodTesting.maxDisputeMoveFeeLovelace + 500_000)
        )
      , ( ProbeCase "cost: route index 1 beside extra input (preserved lovelace)" (argsFor 6 (Just inDatum) red1) (Returns (boolD True))
        , mkTx 5_000_000 5_000_000 resolverHash1 outDatum [extraKeyIn] [proverPkh] 200_000
        )
      , ( ProbeCase "wrong expected_phase -> False" (argsFor 7 (Just inDatum) red0) (Returns (boolD False))
        , mkTx 5_000_000 5_000_000 resolverHash0 outDatum [] [proverPkh] 200_000
        )
      , ( ProbeCase "lazy binding: wrong phase + invalid transition -> False (not fail)" (argsFor 7 (Just inDatum) (prepareSelectedRedeemerData 0 0 0 (oneStepWitnessData "\x81" post) aux)) (Returns (boolD False))
        , mkTx 5_000_000 5_000_000 resolverHash0 outDatum [] [proverPkh] 200_000
        )
      , ( ProbeCase "wrong output script hash -> False" (argsFor 6 (Just inDatum) red0) (Returns (boolD False))
        , mkTx 5_000_000 5_000_000 resolverHash1 outDatum [] [proverPkh] 200_000
        )
      , ( ProbeCase "wrong output state -> False" (argsFor 6 (Just inDatum) red0) (Returns (boolD False))
        , mkTx 5_000_000 5_000_000 resolverHash0 (stepDatum3Data (unPkh proverPkh) (Just (preparedResolutionData 1 res (bytes32 0x00))) defaultExpiryHeader3) [] [proverPkh] 200_000
        )
      , ( ProbeCase "mutated expiry header on output fails" (argsFor 6 (Just inDatum) red0) Fails
        , mkTx 5_000_000 5_000_000 resolverHash0 (stepDatum3Data (unPkh proverPkh) (Just prepared) mutatedHdr) [] [proverPkh] 200_000
        )
      , ( ProbeCase "legacy 2-field output StepDatum fails" (argsFor 6 (Just inDatum) red0) Fails
        , mkTx 5_000_000 5_000_000 resolverHash0 (stepDatumData (unPkh proverPkh) (Just prepared)) [] [proverPkh] 200_000
        )
      , ( ProbeCase "legacy 2-field input StepDatum fails" (argsFor 6 (Just (stepDatumData (unPkh proverPkh) (Just res))) red0) Fails
        , mkTx 5_000_000 5_000_000 resolverHash0 outDatum [] [proverPkh] 200_000
        )
      , ( ProbeCase "sole input over-deducts fee by 1 lovelace fails" (argsFor 6 (Just inDatum) red0) Fails
        , mkTx 5_000_000 4_799_999 resolverHash0 outDatum [] [proverPkh] 200_000
        )
      , ( ProbeCase "fee deducted when extra input present fails" (argsFor 6 (Just inDatum) red0) Fails
        , mkTx 5_000_000 4_999_999 resolverHash0 outDatum [extraKeyIn] [proverPkh] 200_000
        )
      , ( ProbeCase "missing prover signature fails" (argsFor 6 (Just inDatum) red0) Fails
        , mkTx 5_000_000 5_000_000 resolverHash0 outDatum [] [] 200_000
        )
      , ( ProbeCase "Cancel redeemer fails" (argsFor 6 (Just inDatum) (Constr 0 [I 0, I 0])) Fails
        , mkTx 5_000_000 5_000_000 resolverHash0 outDatum [] [proverPkh] 200_000
        )
      , ( ProbeCase "None datum fails" (argsFor 6 Nothing red0) Fails
        , mkTx 5_000_000 5_000_000 resolverHash0 outDatum [] [proverPkh] 200_000
        )
      , ( ProbeCase "out-of-bounds resolver index fails" (argsFor 6 (Just inDatum) (prepareSelectedRedeemerData 0 0 2 tr aux)) Fails
        , mkTx 5_000_000 5_000_000 resolverHash0 outDatum [] [proverPkh] 200_000
        )
      , ( ProbeCase "negative resolver index fails" (argsFor 6 (Just inDatum) (prepareSelectedRedeemerData 0 0 (-1) tr aux)) Fails
        , mkTx 5_000_000 5_000_000 resolverHash0 outDatum [] [proverPkh] 200_000
        )
      ]

continueWinningCases :: [(ProbeCase, Tx -> Tx)]
continueWinningCases =
  let w = "\x80"
      pre = runningState 6 6 w
      post = pre {msPhase = 7, msPc = 7, msWorkRoot = bytes32 0x88}
      tr = oneStepWitnessData w post
      aux = Constr 0 []
      res = resolutionStateData 1 pre (bytes32 0x11) (modelHashMachineState post)
      prepared = preparedResolutionData 1 res (modelHashOneStepEvidence tr aux)
      inDatum = stepDatum3Data (unPkh proverPkh) (Just prepared) defaultExpiryHeader3
      outDatum = stepDatum3Data (unPkh proverPkh) (Just (Constr 0 [I 1])) defaultExpiryHeader3
      mutatedHdr = expiryHeader3 10_000 (unPkh otherPkh) (unSh expiryHash)
      mkTx inLov outLov outHash outDat extraIns txFeeVal = \tx ->
        tx
          { inputs =
              TxInInfo
                threadOutRef
                ( TxOut
                    (scriptAddress resolverHash0)
                    (value inLov [(threadPolicy, threadAssetName, 1)])
                    (OutputDatum (Datum (dataToBuiltinData inDatum)))
                    Nothing
                )
                : extraIns
          , outputs =
              [ TxOut
                  (scriptAddress outHash)
                  (value outLov [(threadPolicy, threadAssetName, 1)])
                  (OutputDatum (Datum (dataToBuiltinData outDat)))
                  Nothing
              ]
          , fee = txFeeVal
          }
      extraKeyIn = TxInInfo otherOutRef (TxOut (pubKeyAddress otherPkh) (adaValue 5_000_000) NoOutputDatum Nothing)
      argsFor phaseIdx mDat auxArg expectedPc =
        [ Constr phaseIdx []
        , B (unSh awardHash)
        , B (unCs threadPolicy)
        , maybe (Constr 1 []) (\d -> Constr 0 [d]) mDat
        , I 0
        , I 0
        , tr
        , auxArg
        , I expectedPc
        , toData threadOutRef
        ]
   in [ ( ProbeCase "cost: Anyone moves without signature, sole input pays fee" (argsFor 6 (Just inDatum) aux 6) (Returns (boolD True))
        , mkTx 5_000_000 4_800_000 awardHash outDatum [] 200_000
        )
      , ( ProbeCase "beside extra input (preserved lovelace)" (argsFor 6 (Just inDatum) aux 6) (Returns (boolD True))
        , mkTx 5_000_000 5_000_000 awardHash outDatum [extraKeyIn] 200_000
        )
      , ( ProbeCase "predicate False (wrong expected_pre_pc) -> False" (argsFor 6 (Just inDatum) aux 99) (Returns (boolD False))
        , mkTx 5_000_000 5_000_000 awardHash outDatum [] 200_000
        )
      , ( ProbeCase "wrong expected_phase -> False" (argsFor 7 (Just inDatum) aux 6) (Returns (boolD False))
        , mkTx 5_000_000 5_000_000 awardHash outDatum [] 200_000
        )
      , ( ProbeCase "tampered auxiliary (evidence_hash mismatch) -> False" (argsFor 6 (Just inDatum) (Constr 1 []) 6) (Returns (boolD False))
        , mkTx 5_000_000 5_000_000 awardHash outDatum [] 200_000
        )
      , ( ProbeCase "wrong award_script_hash -> False" (argsFor 6 (Just inDatum) aux 6) (Returns (boolD False))
        , mkTx 5_000_000 5_000_000 resolverHash1 outDatum [] 200_000
        )
      , ( ProbeCase "wrong output state -> False" (argsFor 6 (Just inDatum) aux 6) (Returns (boolD False))
        , mkTx 5_000_000 5_000_000 awardHash (stepDatum3Data (unPkh proverPkh) (Just (Constr 0 [I 2])) defaultExpiryHeader3) [] 200_000
        )
      , ( ProbeCase "malformed prepared state version ignored downstream (enforced upstream by prepareSelectedValidator) -> True" (argsFor 6 (Just (stepDatum3Data (unPkh proverPkh) (Just (preparedResolutionData 2 res (modelHashOneStepEvidence tr aux))) defaultExpiryHeader3)) aux 6) (Returns (boolD True))
        , mkTx 5_000_000 5_000_000 awardHash outDatum [] 200_000
        )
      , ( ProbeCase "mutated expiry header on output fails" (argsFor 6 (Just inDatum) aux 6) Fails
        , mkTx 5_000_000 5_000_000 awardHash (stepDatum3Data (unPkh proverPkh) (Just (Constr 0 [I 1])) mutatedHdr) [] 200_000
        )
      , ( ProbeCase "legacy 2-field output StepDatum fails" (argsFor 6 (Just inDatum) aux 6) Fails
        , mkTx 5_000_000 5_000_000 awardHash (stepDatumData (unPkh proverPkh) (Just (Constr 0 [I 1]))) [] 200_000
        )
      , ( ProbeCase "over-deducted fee fails" (argsFor 6 (Just inDatum) aux 6) Fails
        , mkTx 5_000_000 4_799_999 awardHash outDatum [] 200_000
        )
      , ( ProbeCase "None datum fails" (argsFor 6 Nothing aux 6) Fails
        , mkTx 5_000_000 5_000_000 awardHash outDatum [] 200_000
        )
      ]

requireSemanticYieldCases :: [(ProbeCase, Tx -> Tx)]
requireSemanticYieldCases =
  let role0 = "RoleZero"
      role1 = "RoleOne"
      ref0 = mkRefInput refOutRef0 yieldHash0 [(authPolicy, TokenName (toBuiltin role0), 1)] (Just yieldHash0)
      ref1 = mkRefInput refOutRef1 yieldHash1 [(authPolicy, TokenName (toBuiltin role1), 1)] (Just yieldHash1)
      baseTx = \tx ->
        tx
          { referenceInputs = [ref0, ref1]
          , withdrawals = [(ScriptCredential yieldHash0, 0), (ScriptCredential yieldHash1, 0)]
          , redeemers =
              [ (Rewarding (ScriptCredential yieldHash0), Constr 0 [])
              , (Rewarding (ScriptCredential yieldHash1), Constr 0 [])
              ]
                <> tx.redeemers
          }
   in [ ( ProbeCase "cost: ref index 0" [B (unCs authPolicy), B role0, I 0] (Returns (B (unSh yieldHash0)))
        , baseTx
        )
      , ( ProbeCase "ref index 1 beside ref 0" [B (unCs authPolicy), B role1, I 1] (Returns (B (unSh yieldHash1)))
        , baseTx
        )
      , ( ProbeCase "negative index fails" [B (unCs authPolicy), B role0, I (-1)] Fails
        , baseTx
        )
      , ( ProbeCase "out-of-bounds index fails" [B (unCs authPolicy), B role0, I 2] Fails
        , baseTx
        )
      , ( ProbeCase "wrong role fails" [B (unCs authPolicy), B role1, I 0] Fails
        , baseTx
        )
      , ( ProbeCase "missing reference script fails" [B (unCs authPolicy), B role0, I 0] Fails
        , \tx -> (baseTx tx) {referenceInputs = [mkRefInput refOutRef0 yieldHash0 [(authPolicy, TokenName (toBuiltin role0), 1)] Nothing]}
        )
      , ( ProbeCase "non-zero withdrawal fails" [B (unCs authPolicy), B role0, I 0] Fails
        , \tx -> (baseTx tx) {withdrawals = [(ScriptCredential yieldHash0, 1), (ScriptCredential yieldHash1, 0)]}
        )
      , ( ProbeCase "missing withdrawal fails" [B (unCs authPolicy), B role0, I 0] Fails
        , \tx ->
            tx
              { referenceInputs = [ref0]
              , withdrawals = []
              }
        )
      , ( ProbeCase "extra token under auth policy fails" [B (unCs authPolicy), B role0, I 0] Fails
        , \tx ->
            (baseTx tx)
              { referenceInputs =
                  [ mkRefInput
                      refOutRef0
                      yieldHash0
                      [(authPolicy, TokenName (toBuiltin role0), 1), (authPolicy, TokenName (toBuiltin role1), 1)]
                      (Just yieldHash0)
                  ]
              }
        )
      ]

requireSemanticYieldsCases :: [(ProbeCase, Tx -> Tx)]
requireSemanticYieldsCases =
  let role0 = "RoleZero"
      role1 = "RoleOne"
      ref0 = mkRefInput refOutRef0 yieldHash0 [(authPolicy, TokenName (toBuiltin role0), 1)] (Just yieldHash0)
      ref1 = mkRefInput refOutRef1 yieldHash1 [(authPolicy, TokenName (toBuiltin role1), 1)] (Just yieldHash1)
      baseTx = \tx ->
        tx
          { referenceInputs = [ref0, ref1]
          , withdrawals = [(ScriptCredential yieldHash0, 0), (ScriptCredential yieldHash1, 0)]
          , redeemers =
              [ (Rewarding (ScriptCredential yieldHash0), Constr 0 [])
              , (Rewarding (ScriptCredential yieldHash1), Constr 0 [])
              ]
                <> tx.redeemers
          }
   in [ ( ProbeCase "empty roles & indices -> True" [B (unCs authPolicy), List [], List []] (Returns (boolD True))
        , baseTx
        )
      , ( ProbeCase "empty roles & extra index -> False" [B (unCs authPolicy), List [], List [I 0]] (Returns (boolD False))
        , baseTx
        )
      , ( ProbeCase "cost: two roles in order -> True" [B (unCs authPolicy), List [B role0, B role1], List [I 0, I 1]] (Returns (boolD True))
        , baseTx
        )
      , ( ProbeCase "fewer indices than roles fails" [B (unCs authPolicy), List [B role0, B role1], List [I 0]] Fails
        , baseTx
        )
      , ( ProbeCase "second role mismatch fails" [B (unCs authPolicy), List [B role0, B role0], List [I 0, I 1]] Fails
        , baseTx
        )
      ]

uniqueSemanticDispatchCases :: [(ProbeCase, Tx -> Tx)]
uniqueSemanticDispatchCases =
  let pre = runningState 8 4 "\x80"
      post = pre {msPc = 5}
      res = resolutionStateData 1 pre (bytes32 0x11) (bytes32 0x22)
      prepared = preparedResolutionData 1 res (bytes32 0x33)
      datum = stepDatumData (unPkh proverPkh) (Just prepared)
      tr = oneStepWitnessData "\x80" post
      extra = [Constr 0 [], I 0, I 0]
      action = Constr 0 ([I 0, I 0, tr] <> extra)
      redeemer = Constr 1 [action]
      dispIn ref h dat =
        TxInInfo
          ref
          (TxOut (scriptAddress h) (adaValue 2_000_000) (OutputDatum (Datum (dataToBuiltinData dat))) Nothing)
      otherKeyIn = TxInInfo otherOutRef (TxOut (pubKeyAddress otherPkh) (adaValue 2_000_000) NoOutputDatum Nothing)
      baseTx = \tx ->
        tx
          { inputs = [otherKeyIn, dispIn threadOutRef resolverHash1 datum]
          , redeemers = (Spending threadOutRef, redeemer) : tx.redeemers
          }
      expected = Constr 0 [prepared, tr, List extra]
   in [ ( ProbeCase "cost: matches 2nd hash beside key input" [List [B (unSh resolverHash0), B (unSh resolverHash1)]] (Returns expected)
        , baseTx
        )
      , ( ProbeCase "no matching input fails" [List [B (unSh resolverHash0)]] Fails
        , baseTx
        )
      , ( ProbeCase "two matching inputs fails" [List [B (unSh resolverHash0), B (unSh resolverHash1)]] Fails
        , \tx ->
            tx
              { inputs = [dispIn threadOutRef resolverHash0 datum, dispIn otherOutRef resolverHash1 datum]
              , redeemers = (Spending threadOutRef, redeemer) : (Spending otherOutRef, redeemer) : tx.redeemers
              }
        )
      , ( ProbeCase "missing spend redeemer fails" [List [B (unSh resolverHash1)]] Fails
        , \tx -> tx {inputs = [dispIn threadOutRef resolverHash1 datum]}
        )
      , ( ProbeCase "Cancel redeemer fails" [List [B (unSh resolverHash1)]] Fails
        , \tx ->
            tx
              { inputs = [dispIn threadOutRef resolverHash1 datum]
              , redeemers = (Spending threadOutRef, Constr 0 [I 0, I 0]) : tx.redeemers
              }
        )
      , ( ProbeCase "None datum state fails" [List [B (unSh resolverHash1)]] Fails
        , \tx ->
            tx
              { inputs = [dispIn threadOutRef resolverHash1 (stepDatumData (unPkh proverPkh) Nothing)]
              , redeemers = (Spending threadOutRef, redeemer) : tx.redeemers
              }
        )
      ]

middleDispatchCases :: [(ProbeCase, Tx -> Tx)]
middleDispatchCases =
  let pre = runningState 8 4 "\x80"
      post = pre {msPc = 5}
      res = resolutionStateData 1 pre (bytes32 0x11) (bytes32 0x22)
      prepared = preparedResolutionData 1 res (bytes32 0x33)
      datum = stepDatumData (unPkh proverPkh) (Just prepared)
      tr = oneStepWitnessData "\x80" post
      auxFields = [I 7, B "\xab\xcd"]
      aux = Constr 3 auxFields
      mkTx extra = \tx ->
        tx
          { inputs =
              [ TxInInfo
                  threadOutRef
                  (TxOut (scriptAddress resolverHash0) (adaValue 2_000_000) (OutputDatum (Datum (dataToBuiltinData datum))) Nothing)
              ]
          , redeemers = (Spending threadOutRef, Constr 1 [Constr 0 ([I 0, I 0, tr] <> extra)]) : tx.redeemers
          }
      hashes = List [B (unSh resolverHash0)]
      expected = Constr 0 [stateToData pre, tr, List auxFields]
   in [ ( ProbeCase "cost: valid middle_dispatch" [hashes, I 4, I 3] (Returns expected)
        , mkTx [aux, I 4, I 0]
        )
      , ( ProbeCase "wrong role fails" [hashes, I 5, I 3] Fails
        , mkTx [aux, I 4, I 0]
        )
      , ( ProbeCase "wrong auxiliary_tag fails" [hashes, I 4, I 2] Fails
        , mkTx [aux, I 4, I 0]
        )
      , ( ProbeCase "too few extra fields fails" [hashes, I 4, I 3] Fails
        , mkTx [aux, I 4]
        )
      , ( ProbeCase "too many extra fields fails" [hashes, I 4, I 3] Fails
        , mkTx [aux, I 4, I 0, I 9]
        )
      ]

uniquePhaseADispatchCases :: [(ProbeCase, Tx -> Tx)]
uniquePhaseADispatchCases =
  let pre = runningState 5 4 "\x80"
      post = pre {msPc = 5}
      res = resolutionStateData 1 pre (bytes32 0x11) (bytes32 0x22)
      prepared = preparedResolutionData 1 res (bytes32 0x33)
      datum = stepDatumData (unPkh proverPkh) (Just prepared)
      tr = oneStepWitnessData "\x80" post
      red = phaseARedeemerData 0 0 tr 6 0 "\x80" 0 0
      dispIn ref =
        TxInInfo
          ref
          (TxOut (scriptAddress resolverHash0) (adaValue 2_000_000) (OutputDatum (Datum (dataToBuiltinData datum))) Nothing)
      otherKeyIn = TxInInfo otherOutRef (TxOut (pubKeyAddress otherPkh) (adaValue 2_000_000) NoOutputDatum Nothing)
      expected = Constr 0 [datum, red, toData threadOutRef]
   in [ ( ProbeCase "cost: unique phase-A dispatch beside key input" [B (unSh resolverHash0)] (Returns expected)
        , \tx -> tx {inputs = [otherKeyIn, dispIn threadOutRef], redeemers = (Spending threadOutRef, red) : tx.redeemers}
        )
      , ( ProbeCase "no matching input fails" [B (unSh resolverHash1)] Fails
        , \tx -> tx {inputs = [dispIn threadOutRef], redeemers = (Spending threadOutRef, red) : tx.redeemers}
        )
      , ( ProbeCase "two matching inputs fails" [B (unSh resolverHash0)] Fails
        , \tx -> tx {inputs = [dispIn threadOutRef, dispIn otherOutRef], redeemers = (Spending threadOutRef, red) : (Spending otherOutRef, red) : tx.redeemers}
        )
      , ( ProbeCase "NoDatum fails" [B (unSh resolverHash0)] Fails
        , \tx ->
            tx
              { inputs = [TxInInfo threadOutRef (TxOut (scriptAddress resolverHash0) (adaValue 2_000_000) NoOutputDatum Nothing)]
              , redeemers = (Spending threadOutRef, red) : tx.redeemers
              }
        )
      ]

uniqueAssetFoldDispatchCases :: [(ProbeCase, Tx -> Tx)]
uniqueAssetFoldDispatchCases =
  let claim = assetFoldClaimData (bytes28 0xab) "tok" 42
      red = assetFoldRedeemerData claim
      args = [B (unSh replayHash), B (unSh outputHash), B (unSh mintHash)]
      mkIn ref h = TxInInfo ref (TxOut (scriptAddress h) (adaValue 2_000_000) NoOutputDatum Nothing)
      otherKeyIn = TxInInfo otherOutRef (TxOut (pubKeyAddress otherPkh) (adaValue 2_000_000) NoOutputDatum Nothing)
   in [ ( ProbeCase "cost: matches replay_hash" args (Returns (Constr 0 [B (unSh replayHash), claim]))
        , \tx -> tx {inputs = [otherKeyIn, mkIn threadOutRef replayHash], redeemers = (Spending threadOutRef, red) : tx.redeemers}
        )
      , ( ProbeCase "matches output_hash" args (Returns (Constr 0 [B (unSh outputHash), claim]))
        , \tx -> tx {inputs = [mkIn threadOutRef outputHash], redeemers = (Spending threadOutRef, red) : tx.redeemers}
        )
      , ( ProbeCase "matches mint_hash" args (Returns (Constr 0 [B (unSh mintHash), claim]))
        , \tx -> tx {inputs = [mkIn threadOutRef mintHash], redeemers = (Spending threadOutRef, red) : tx.redeemers}
        )
      , ( ProbeCase "no matching input fails" args Fails
        , \tx -> tx {inputs = [mkIn threadOutRef resolverHash0], redeemers = (Spending threadOutRef, red) : tx.redeemers}
        )
      , ( ProbeCase "two matching inputs (replay + output) fails" args Fails
        , \tx ->
            tx
              { inputs = [mkIn threadOutRef replayHash, mkIn otherOutRef outputHash]
              , redeemers = (Spending threadOutRef, red) : (Spending otherOutRef, red) : tx.redeemers
              }
        )
      , ( ProbeCase "Cancel redeemer fails" args Fails
        , \tx -> tx {inputs = [mkIn threadOutRef replayHash], redeemers = (Spending threadOutRef, Constr 0 [I 0, I 0]) : tx.redeemers}
        )
      ]

holderReleasesCases :: [(ProbeCase, Tx -> Tx)]
holderReleasesCases =
  let threadIn = TxInInfo threadOutRef (TxOut (scriptAddress prepareHash) (value 2_000_000 [(threadPolicy, threadAssetName, 1)]) NoOutputDatum Nothing)
      adaOnlyIn = TxInInfo threadOutRef (TxOut (scriptAddress prepareHash) (adaValue 2_000_000) NoOutputDatum Nothing)
      otherIn = TxInInfo otherOutRef (TxOut (pubKeyAddress otherPkh) (adaValue 2_000_000) NoOutputDatum Nothing)
      args = [B (unCs threadPolicy), B (unSh expiryHash), toData threadOutRef]
   in [ ( ProbeCase "cost: withdrawal present and own input holds thread token" args (Returns (boolD True))
        , \tx ->
            tx
              { inputs = [otherIn, threadIn]
              , withdrawals = [(ScriptCredential expiryHash, 0), (PubKeyCredential otherPkh, 0)]
              }
        )
      , ( ProbeCase "missing expiry withdrawal -> False" args (Returns (boolD False))
        , \tx -> tx {inputs = [threadIn], withdrawals = [(ScriptCredential yieldHash0, 0)]}
        )
      , ( ProbeCase "own input holds no thread token (receipt) -> False" args (Returns (boolD False))
        , \tx -> tx {inputs = [adaOnlyIn], withdrawals = [(ScriptCredential expiryHash, 0)]}
        )
      , ( ProbeCase "own input absent from tx.inputs -> False" args (Returns (boolD False))
        , \tx -> tx {inputs = [otherIn], withdrawals = [(ScriptCredential expiryHash, 0)]}
        )
      ]

holderReleasesFromDatumCases :: [(ProbeCase, Tx -> Tx)]
holderReleasesFromDatumCases =
  let threadIn = TxInInfo threadOutRef (TxOut (scriptAddress prepareHash) (value 2_000_000 [(threadPolicy, threadAssetName, 1)]) NoOutputDatum Nothing)
      adaOnlyIn = TxInInfo threadOutRef (TxOut (scriptAddress prepareHash) (adaValue 2_000_000) NoOutputDatum Nothing)
      otherIn = TxInInfo otherOutRef (TxOut (pubKeyAddress otherPkh) (adaValue 2_000_000) NoOutputDatum Nothing)
      datum3 = stepDatum3Data (unPkh proverPkh) (Just (Constr 0 [I 1])) defaultExpiryHeader3
      datum2 = stepDatumData (unPkh proverPkh) (Just (Constr 0 [I 1]))
      argsFor d = [B (unCs threadPolicy), d, toData threadOutRef]
   in [ ( ProbeCase "3-field StepDatum with matching expiry withdrawal -> True" (argsFor datum3) (Returns (boolD True))
        , \tx -> tx {inputs = [otherIn, threadIn], withdrawals = [(ScriptCredential expiryHash, 0)]}
        )
      , ( ProbeCase "3-field StepDatum with wrong withdrawal hash -> False" (argsFor datum3) (Returns (boolD False))
        , \tx -> tx {inputs = [threadIn], withdrawals = [(ScriptCredential yieldHash0, 0)]}
        )
      , ( ProbeCase "3-field StepDatum without thread token on own input -> False" (argsFor datum3) (Returns (boolD False))
        , \tx -> tx {inputs = [adaOnlyIn], withdrawals = [(ScriptCredential expiryHash, 0)]}
        )
      , ( ProbeCase "legacy 2-field StepDatum fails" (argsFor datum2) Fails
        , \tx -> tx {inputs = [threadIn], withdrawals = [(ScriptCredential expiryHash, 0)]}
        )
      ]

expiresCases :: [(ProbeCase, Tx -> Tx)]
expiresCases =
  let startedAt = 10_000
      duration = 50_000
      hdr3 = expiryHeader3 startedAt (unPkh defenderPkh) (unSh expiryHash)
      datum = stepDatum3Data (unPkh proverPkh) (Just (Constr 0 [I 1])) hdr3
      legacyDatum = stepDatumData (unPkh proverPkh) (Just (Constr 0 [threadHeaderData startedAt (unPkh defenderPkh), I 1]))
      caseHash = ScriptHash (toBuiltin (unCs threadPolicy))
      threadInWith d ref lov toks =
        TxInInfo
          ref
          ( TxOut
              (scriptAddress prepareHash)
              (value lov toks)
              (OutputDatum (Datum (dataToBuiltinData d)))
              Nothing
          )
      threadIn = threadInWith datum
      otherKeyIn = TxInInfo otherOutRef (TxOut (pubKeyAddress otherPkh) (adaValue 5_000_000) NoOutputDatum Nothing)
      caseIn ref = TxInInfo ref (TxOut (scriptAddress caseHash) (adaValue 2_000_000) NoOutputDatum Nothing)
      refundOut addr lov outDat = TxOut addr (adaValue lov) outDat Nothing
      tagDatum = OutputDatum (Datum (dataToBuiltinData (toData threadOutRef)))
      rangeFrom t = Interval (LowerBound (Finite (POSIXTime t)) True) (UpperBound PosInf True)
      unboundedRange = Interval (LowerBound NegInf True) (UpperBound PosInf True)
      args = [B (unCs threadPolicy), I duration]
      baseTx inLov feeVal outLov lowerTime = \tx ->
        tx
          { inputs = [threadIn threadOutRef inLov [(threadPolicy, threadAssetName, 1)]]
          , outputs = [refundOut (pubKeyAddress defenderPkh) outLov tagDatum]
          , fee = feeVal
          , mint = (threadPolicy, threadAssetName, -1) : tx.mint
          , validRange = rangeFrom lowerTime
          }
   in [ ( ProbeCase "cost: sole input expires with fee allowance" args (Returns (boolD True))
        , baseTx 5_000_000 300_000 4_700_000 (startedAt + duration + 1)
        )
      , ( ProbeCase "sole input caps fee allowance at maxDisputeMoveFeeLovelace" args (Returns (boolD True))
        , baseTx 5_000_000 (preprodTesting.maxDisputeMoveFeeLovelace + 400_000) (5_000_000 - preprodTesting.maxDisputeMoveFeeLovelace) (startedAt + duration + 1)
        )
      , ( ProbeCase "cost: multi-input skips unrelated defender inline datum before refund" args (Returns (boolD True))
        , \tx ->
            let t = baseTx 5_000_000 300_000 5_000_000 (startedAt + duration + 1) tx
             in t
                  { inputs = otherKeyIn : t.inputs
                  , outputs =
                      refundOut (pubKeyAddress defenderPkh) 5_000_000 (OutputDatum (Datum (dataToBuiltinData (I 42))))
                        : t.outputs
                  }
        )
      , ( ProbeCase "exact lower == started + duration -> False" args (Returns (boolD False))
        , baseTx 5_000_000 300_000 5_000_000 (startedAt + duration)
        )
      , ( ProbeCase "missing thread burn -> False" args (Returns (boolD False))
        , \tx -> (baseTx 5_000_000 300_000 5_000_000 (startedAt + duration + 1) tx) {mint = tx.mint}
        )
      , ( ProbeCase "refund short by 1 lovelace -> False" args (Returns (boolD False))
        , baseTx 5_000_000 300_000 4_699_999 (startedAt + duration + 1)
        )
      , ( ProbeCase "multi-input deducting fee -> False" args (Returns (boolD False))
        , \tx ->
            let t = baseTx 5_000_000 300_000 4_999_999 (startedAt + duration + 1) tx
             in t {inputs = otherKeyIn : t.inputs}
        )
      , ( ProbeCase "staked defender address -> False" args (Returns (boolD False))
        , \tx ->
            (baseTx 5_000_000 300_000 5_000_000 (startedAt + duration + 1) tx)
              {outputs = [refundOut (stakedPubKeyAddress defenderPkh) 5_000_000 tagDatum]}
        )
      , ( ProbeCase "wrong out-ref tag datum -> False" args (Returns (boolD False))
        , \tx ->
            (baseTx 5_000_000 300_000 5_000_000 (startedAt + duration + 1) tx)
              {outputs = [refundOut (pubKeyAddress defenderPkh) 5_000_000 (OutputDatum (Datum (dataToBuiltinData (toData otherOutRef))))]}
        )
      , ( ProbeCase "zero thread inputs fails" args Fails
        , \tx -> (baseTx 5_000_000 300_000 5_000_000 (startedAt + duration + 1) tx) {inputs = [otherKeyIn]}
        )
      , ( ProbeCase "two thread inputs fails" args Fails
        , \tx ->
            let t = baseTx 5_000_000 300_000 5_000_000 (startedAt + duration + 1) tx
             in t {inputs = threadIn otherOutRef 2_000_000 [(threadPolicy, threadAssetName, 1)] : t.inputs}
        )
      , ( ProbeCase "case-validator input before thread fails" args Fails
        , \tx ->
            let t = baseTx 5_000_000 300_000 5_000_000 (startedAt + duration + 1) tx
             in t {inputs = caseIn (TxOutRef (TxId (toBuiltin (bytes32 0x10))) 0) : t.inputs}
        )
      , ( ProbeCase "case-validator input after thread fails" args Fails
        , \tx ->
            let t = baseTx 5_000_000 300_000 5_000_000 (startedAt + duration + 1) tx
             in t {inputs = t.inputs <> [caseIn (TxOutRef (TxId (toBuiltin (bytes32 0xfe))) 0)]}
        )
      , ( ProbeCase "thread input holding qty 2 fails" args Fails
        , \tx ->
            let t = baseTx 5_000_000 300_000 5_000_000 (startedAt + duration + 1) tx
             in t {inputs = [threadIn threadOutRef 5_000_000 [(threadPolicy, threadAssetName, 2)]]}
        )
      , ( ProbeCase "thread input holding two thread asset names fails" args Fails
        , \tx ->
            let t = baseTx 5_000_000 300_000 5_000_000 (startedAt + duration + 1) tx
             in t {inputs = [threadIn threadOutRef 5_000_000 [(threadPolicy, threadAssetName, 1), (threadPolicy, TokenName "other", 1)]]}
        )
      , ( ProbeCase "unbounded lower validity bound fails" args Fails
        , \tx -> (baseTx 5_000_000 300_000 5_000_000 (startedAt + duration + 1) tx) {validRange = unboundedRange}
        )
      , ( ProbeCase "legacy 2-field StepDatum fails" args Fails
        , \tx -> (baseTx 5_000_000 300_000 5_000_000 (startedAt + duration + 1) tx) {inputs = [threadInWith legacyDatum threadOutRef 5_000_000 [(threadPolicy, threadAssetName, 1)]]}
        )
      ]

-- 3. D2 same-name sibling-thread uniqueness tests -----------------------------

{- | Direct Plutarch-side verification that 'prepareSelectedValidator' and
'semanticWinningValidator' inherit 'pthreadInput''s D2 fix: spending two inputs
carrying the same computation-thread token name in one transaction is rejected.
-}
d2SiblingUniquenessTests :: TestTree
d2SiblingUniquenessTests =
  testGroup
    "D2 same-name sibling thread uniqueness"
    [ testCase "prepareSelectedValidator rejects duplicate same-name thread input" $ do
        let w = "\x80"
            pre = runningState 6 6 w
            post = pre {msPhase = 7, msPc = 7, msWorkRoot = bytes32 0x88}
            tr = oneStepWitnessData w post
            aux = Constr 0 []
            res = resolutionStateData 1 pre (bytes32 0x11) (modelHashMachineState post)
            prepared = preparedResolutionData 1 res (modelHashOneStepEvidence tr aux)
            inDatum = stepDatum3Data (unPkh proverPkh) (Just res) defaultExpiryHeader3
            outDatum = stepDatum3Data (unPkh proverPkh) (Just prepared) defaultExpiryHeader3
            red = prepareSelectedRedeemerData 0 0 0 tr aux
            mkIn ref =
              TxInInfo
                ref
                ( TxOut
                    (scriptAddress prepareHash)
                    (value 5_000_000 [(threadPolicy, threadAssetName, 1)])
                    (OutputDatum (Datum (dataToBuiltinData inDatum)))
                    Nothing
                )
            txSingle =
              emptyTx
                { inputs = [mkIn threadOutRef]
                , outputs =
                    [ TxOut
                        (scriptAddress resolverHash0)
                        (value 5_000_000 [(threadPolicy, threadAssetName, 1)])
                        (OutputDatum (Datum (dataToBuiltinData outDatum)))
                        Nothing
                    ]
                , signatories = [proverPkh]
                , redeemers = [(Spending threadOutRef, red)]
                }
            tx =
              txSingle
                { inputs = [mkIn threadOutRef, mkIn otherOutRef]
                , redeemers = [(Spending threadOutRef, red), (Spending otherOutRef, red)]
                }
            script = compiled (prepareSelectedValidator preprodTesting 6)
            mkSpendCtx t =
              let ctx = toData (mintingContext t {mint = [(threadPolicy, threadAssetName, 1)], redeemers = (Minting threadPolicy, Constr 0 []) : t.redeemers} threadPolicy)
               in Constr 0 [patTxInfo ctx, red, Constr 1 [toData threadOutRef, Constr 0 [inDatum]]]
            (singleEval, _) = evaluated script [List [B (unSh resolverHash0)], B (unCs threadPolicy), mkSpendCtx txSingle]
            (resEval, _) = evaluated script [List [B (unSh resolverHash0)], B (unCs threadPolicy), mkSpendCtx tx]
        assertBool "expected single thread input to be accepted" (isJust singleEval)
        assertBool "expected duplicate same-name thread input to be rejected" (isNothing resEval)
    , testCase "semanticWinningValidator rejects duplicate same-name thread input" $ do
        let w = "\x80"
            pre = runningState 6 6 w
            post = pre {msPhase = 7, msPc = 7, msWorkRoot = bytes32 0x88}
            tr = oneStepWitnessData w post
            aux = Constr 0 []
            res = resolutionStateData 1 pre (bytes32 0x11) (modelHashMachineState post)
            prepared = preparedResolutionData 1 res (modelHashOneStepEvidence tr aux)
            inDatum = stepDatum3Data (unPkh proverPkh) (Just prepared) defaultExpiryHeader3
            outDatum = stepDatum3Data (unPkh proverPkh) (Just (Constr 0 [I 1])) defaultExpiryHeader3
            red = Constr 1 [Constr 0 [I 0, I 0, tr]]
            mkIn ref =
              TxInInfo
                ref
                ( TxOut
                    (scriptAddress resolverHash0)
                    (value 5_000_000 [(threadPolicy, threadAssetName, 1)])
                    (OutputDatum (Datum (dataToBuiltinData inDatum)))
                    Nothing
                )
            txSingle =
              emptyTx
                { inputs = [mkIn threadOutRef]
                , outputs =
                    [ TxOut
                        (scriptAddress awardHash)
                        (value 5_000_000 [(threadPolicy, threadAssetName, 1)])
                        (OutputDatum (Datum (dataToBuiltinData outDatum)))
                        Nothing
                    ]
                , redeemers = [(Spending threadOutRef, red)]
                }
            tx =
              txSingle
                { inputs = [mkIn threadOutRef, mkIn otherOutRef]
                , redeemers = [(Spending threadOutRef, red), (Spending otherOutRef, red)]
                }
            script =
              compiled $
                semanticWinningValidator preprodTesting 6 $ \_ _ k ->
                  k 0 0 (pconstant tr) (pconstant aux) (\_ -> pconstant True)
            mkSpendCtx t =
              let ctx = toData (mintingContext t {mint = [(threadPolicy, threadAssetName, 1)], redeemers = (Minting threadPolicy, Constr 0 []) : t.redeemers} threadPolicy)
               in Constr 0 [patTxInfo ctx, red, Constr 1 [toData threadOutRef, Constr 0 [inDatum]]]
            (singleEval, _) = evaluated script [B (unSh awardHash), B (unCs threadPolicy), mkSpendCtx txSingle]
            (resEval, _) = evaluated script [B (unSh awardHash), B (unCs threadPolicy), mkSpendCtx tx]
        assertBool "expected single thread input to be accepted" (isJust singleEval)
        assertBool "expected duplicate same-name thread input to be rejected" (isNothing resEval)
    ]
  where
    patTxInfo (Constr 0 (info : _)) = info
    patTxInfo _ = error "unexpected ScriptContext shape"
