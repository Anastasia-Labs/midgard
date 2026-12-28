{-# LANGUAGE OverloadedStrings #-}

{- | Kernel probe tests for K080-vt-case across all 6 Aiken modules:

* @validation_trace_claim_v1@ (9 probes: @encode_transaction_field_scan_witness@
  and all 8 public functions of @validation_claim_v1@);
* @validation_trace_case_v1@ (24 probes: 15 @validation_case_v1@ functions,
  3 @validation_case_config_v1@ tx-context functions, @dispute_bond_v1.spend@,
  and 5 @validation_case_thread_v1@ functions);
* Independent verification of the @validation-initial-state-v1-golden.test.ak@
  state CBOR & state hash goldens and @dispute-bond-v1.test.ak@ treasury hash.
-}
module Kernels.ValidationTraceCase (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.ValidationTraceCaseModel
import Midgard.Env (Env (..), preprodTesting, protocolTreasuryScriptHash)
import Midgard.FaultProof.ValidationTrace.Case
import Midgard.FaultProof.ValidationTrace.CaseThread
import Midgard.FaultProof.ValidationTrace.Claim
import Midgard.FaultProof.ValidationTrace.Core (
  maxDisputeDurationMilliseconds,
  phaseCanonicalDecode,
  phaseCek,
  phaseTerminal,
  turnAwaitingChallenger,
  turnAwaitingOperator,
  turnReadyForOneStep,
  verdictAccepted,
  verdictPending,
  verdictRejected,
  winnerChallengerWins,
  winnerDefenderWins,
  winnerNeitherClaimValid,
 )
import Midgard.Lib.Context (txReferenceInputs)
import Midgard.Lib.Data (pat, pconstrOf)
import Midgard.Lib.NativeTx.FieldAccess.Doors (emptyFieldCommitment)
import Midgard.Lib.TransitionTrace (
  eventToStepRootDomain,
  forcedTransactionsV1RootDomain,
  transactionsV1RootDomain,
  transitionTraceRootDomain,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  PubKeyHash (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  dataToBuiltinData,
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), ofTransaction, probe, probeWith)
import Testing.Tx (Tx (..), adaValue, value)

-- Helpers ---------------------------------------------------------------------

boolOut :: Term s PBool -> Term s PData
boolOut b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

intOut :: Term s PInteger -> Term s PData
intOut x = pforgetData (pdata x)

bsOut :: Term s PByteString -> Term s PData
bsOut x = pforgetData (pdata x)

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str i a = pasByteStr # pat i a

int :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
int i a = pasInt # pat i a

mkTxOut :: Credential -> Maybe Data -> [(ByteString, ByteString, Integer)] -> TxOut
mkTxOut cred mDatum toks =
  TxOut
    { txOutAddress = Address cred Nothing
    , txOutValue =
        if null toks
          then adaValue 5_000_000
          else value 5_000_000 [(CurrencySymbol (toBuiltin p), TokenName (toBuiltin n), q) | (p, n, q) <- toks]
    , txOutDatum = maybe NoOutputDatum (OutputDatum . Datum . dataToBuiltinData) mDatum
    , txOutReferenceScript = Nothing
    }

mkIn :: ByteString -> Integer -> TxOut -> TxInInfo
mkIn txId idx out = TxInInfo (TxOutRef (TxId (toBuiltin txId)) idx) out

scriptCred :: ByteString -> Credential
scriptCred = ScriptCredential . ScriptHash . toBuiltin

pkhCred :: ByteString -> Credential
pkhCred = PubKeyCredential . PubKeyHash . toBuiltin

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "K080 validation-trace claim, case, config, bond, and thread"
    [ goldenConsistencyTests
    , claimProbes ledger
    , casePureProbes ledger
    , caseTxProbes ledger
    , threadProbes ledger
    ]

-- 0. Independent golden sanity checks -----------------------------------------

goldenConsistencyTests :: TestTree
goldenConsistencyTests =
  testGroup
    "golden cross-checks"
    [ testCase "treasury script hash matches dispute-bond-v1.test.ak golden" $
        assertEqual "treasury hash" goldenTreasuryScriptHash (protocolTreasuryScriptHash preprodTesting)
    , testCase "header_a context CBOR model matches golden" $
        assertEqual "header_a" goldenContextHeaderA (deriveValidationContextCborModel headerSpecA)
    , testCase "header_b context CBOR model matches golden" $
        assertEqual "header_b" goldenContextHeaderB (deriveValidationContextCborModel headerSpecB)
    , testCase "minimal_spend_a initial state model matches golden CBOR and hash" $ do
        let st = deriveInitialStateModel headerSpecA (eventKeyL2 minimalSpendTxId) False minimalSpendTxId minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths goldenMinimalSpendA_PreRoot
        assertEqual "cbor" goldenMinimalSpendA_StateCbor (encodeMachineStateModel st)
        assertEqual "hash" goldenMinimalSpendA_StateHash (hashMachineStateModel st)
    , testCase "minimal_spend_b initial state model matches golden CBOR and hash" $ do
        let st = deriveInitialStateModel headerSpecB (eventKeyL2 minimalSpendTxId) False minimalSpendTxId minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths goldenMinimalSpendB_PreRoot
        assertEqual "cbor" goldenMinimalSpendB_StateCbor (encodeMachineStateModel st)
        assertEqual "hash" goldenMinimalSpendB_StateHash (hashMachineStateModel st)
    , testCase "multi_redeemer_a initial state model matches golden CBOR and hash" $ do
        let st = deriveInitialStateModel headerSpecA (eventKeyL2 multiRedeemerTxId) False multiRedeemerTxId multiRedeemerCompact multiRedeemerWitnessSet multiRedeemerLengths goldenMultiRedeemerA_PreRoot
        assertEqual "cbor" goldenMultiRedeemerA_StateCbor (encodeMachineStateModel st)
        assertEqual "hash" goldenMultiRedeemerA_StateHash (hashMachineStateModel st)
    , testCase "max_redeemers_field_a initial state model matches golden CBOR and hash" $ do
        let st = deriveInitialStateModel headerSpecA (eventKeyL2 maxRedeemersTxId) False maxRedeemersTxId maxRedeemersCompact maxRedeemersWitnessSet maxRedeemersLengths goldenMaxRedeemersA_PreRoot
        assertEqual "cbor" goldenMaxRedeemersA_StateCbor (encodeMachineStateModel st)
        assertEqual "hash" goldenMaxRedeemersA_StateHash (hashMachineStateModel st)
    , testCase "forced_spend_a initial state model matches golden CBOR and hash" $ do
        let st = deriveInitialStateModel headerSpecA (eventKeyForced forcedSpendOrderRef) True forcedSpendTxId forcedSpendCompact forcedSpendWitnessSet forcedSpendLengths goldenForcedSpendA_PreRoot
        assertEqual "cbor" goldenForcedSpendA_StateCbor (encodeMachineStateModel st)
        assertEqual "hash" goldenForcedSpendA_StateHash (hashMachineStateModel st)
    , testCase "forced_spend_b initial state model matches golden CBOR and hash" $ do
        let st = deriveInitialStateModel headerSpecB (eventKeyForced forcedSpendOrderRef) True forcedSpendTxId forcedSpendCompact forcedSpendWitnessSet forcedSpendLengths goldenForcedSpendB_PreRoot
        assertEqual "cbor" goldenForcedSpendB_StateCbor (encodeMachineStateModel st)
        assertEqual "hash" goldenForcedSpendB_StateHash (hashMachineStateModel st)
    , testCase "funding constants match preprod-testing profile" $ do
        assertEqual "fraudProofOutputLovelace" 2_000_000 preprodTesting.fraudProofOutputLovelace
        assertEqual "threadReserveLovelace" (67 * 1_200_000) (threadReserveLovelace preprodTesting)
        assertEqual "threadFloorLovelace" (2_000_000 + 67 * 1_200_000) (threadFloorLovelace preprodTesting)
        assertEqual "caseFloorLovelace" (2_000_000 + 1_200_000) (caseFloorLovelace preprodTesting)
    ]

-- 1. Validation claim probes (validation_trace_claim_v1) ----------------------

-- | Authenticated normal claim bundle: (header, witness, expectedWitnessSet).
mkNormalClaim ::
  ByteString ->
  ByteString ->
  ByteString ->
  ByteString ->
  (Data, Data, Data)
mkNormalClaim txId compact ws lengths =
  let ek = eventKeyL2 txId
      stepVal = transitionStepD 1 0 ek 2 goldenMinimalSpendA_PreRoot (h32 0xaa)
      etsVal = eventToStepValD 0 2
      srcVal = l2TxSourceD txId compact ws lengths
      tsPhas = mpfRoot1 (serialiseDataBS (I 0)) (serialiseDataBS stepVal)
      tsRoot = commitCountedRootModel transitionTraceRootDomain tsPhas 1
      etsPhas = mpfRoot1 (serialiseDataBS ek) (serialiseDataBS etsVal)
      etsRoot = commitCountedRootModel eventToStepRootDomain etsPhas 1
      srcPhas = mpfRoot1 txId (serialiseDataBS srcVal)
      srcRoot = commitCountedRootModel transactionsV1RootDomain srcPhas 1
      hdr =
        headerD
          headerSpecA
            { hdrTxsRoot = srcRoot
            , hdrTraceRoot = tsRoot
            , hdrEtsRoot = etsRoot
            , hdrL2Count = 1
            , hdrTotalEventCount = 1
            , hdrTransitionStepCount = 1
            }
      tsm = rootMembershipD transitionTraceRootDomain tsRoot tsPhas 1 (I 0) stepVal []
      ets = rootMembershipD eventToStepRootDomain etsRoot etsPhas 1 ek etsVal []
      src = normalValidationSourceD (rootMembershipD transactionsV1RootDomain srcRoot srcPhas 1 (B txId) srcVal [])
   in (hdr, claimWitnessD 1 tsm ets src, witnessSetDataOf ws)

-- | Authenticated forced claim bundle with 2-element MPF tries (depth-1 Leaf proofs).
mkForcedClaim2 :: (Data, Data, Data)
mkForcedClaim2 =
  let ek0 = eventKeyWithdrawal (outRefD (h32 0x09) 0)
      ek1 = eventKeyForced forcedSpendOrderRef
      step0 = transitionStepD 1 0 ek0 0 (h32 0x10) (h32 0x11)
      step1 = transitionStepD 1 1 ek1 1 (h32 0x11) (h32 0x12)
      ets0 = eventToStepValD 0 0
      ets1 = eventToStepValD 1 1
      forcedVal = forcedInclusionTxD forcedSpendTxId forcedSpendCompact forcedSpendWitnessSet forcedSpendLengths (Constr 0 [])
      (tsPhas, _tsP0, tsP1) = mpfRoot2 (serialiseDataBS (I 0), serialiseDataBS step0) (serialiseDataBS (I 1), serialiseDataBS step1)
      tsRoot = commitCountedRootModel transitionTraceRootDomain tsPhas 2
      (etsPhas, _etsP0, etsP1) = mpfRoot2 (serialiseDataBS ek0, serialiseDataBS ets0) (serialiseDataBS ek1, serialiseDataBS ets1)
      etsRoot = commitCountedRootModel eventToStepRootDomain etsPhas 2
      fPhas = mpfRoot1 (serialiseDataBS forcedSpendOrderRef) (serialiseDataBS forcedVal)
      fRoot = commitCountedRootModel forcedTransactionsV1RootDomain fPhas 1
      hdr =
        headerD
          headerSpecA
            { hdrForcedRoot = fRoot
            , hdrTraceRoot = tsRoot
            , hdrEtsRoot = etsRoot
            , hdrForcedCount = 1
            , hdrTotalEventCount = 2
            , hdrTransitionStepCount = 2
            }
      tsm = rootMembershipD transitionTraceRootDomain tsRoot tsPhas 2 (I 1) step1 [tsP1]
      ets = rootMembershipD eventToStepRootDomain etsRoot etsPhas 2 ek1 ets1 [etsP1]
      src = forcedValidationSourceD (rootMembershipD forcedTransactionsV1RootDomain fRoot fPhas 1 forcedSpendOrderRef forcedVal [])
   in (hdr, claimWitnessD 1 tsm ets src, witnessSetDataOf forcedSpendWitnessSet)

claimProbes :: Ledger -> TestTree
claimProbes ledger =
  testGroup
    "validation_trace_claim_v1"
    [ probe
        ledger
        "validation_trace_claim_v1.encode_transaction_field_scan_witness.mint"
        ( plam $ \a ->
            bsOut $
              pencodeTransactionFieldScanWitness
                # str 0 a
                # str 1 a
                # str 2 a
                # str 3 a
                # int 4 a
                # int 5 a
                # int 6 a
                # int 7 a
                # int 8 a
        )
        fieldScanWitnessCases
    , probe
        ledger
        "validation_trace_claim_v1.claim_event_key.mint"
        (plam $ \a -> pclaimEventKey (pat 0 a))
        claimEventKeyCases
    , probe
        ledger
        "validation_trace_claim_v1.derive_validation_context_cbor.mint"
        (plam $ \a -> bsOut (pderiveValidationContextCbor # pat 1 a # pat 2 a # pat 3 a # pat 0 a))
        deriveContextCases
    , probe
        ledger
        "validation_trace_claim_v1.derive_initial_state.mint"
        (plam $ \a -> pderiveInitialState # pat 4 a # pat 5 a # pat 6 a # pat 0 a # pat 1 a # pat 2 a # str 3 a)
        deriveInitialStateCases
    , probe
        ledger
        "validation_trace_claim_v1.committed_claim_structure_is_valid.mint"
        (plam $ \a -> boolOut (pcommittedClaimStructureIsValid # pat 0 a # pat 1 a))
        claimStructureCases
    , probe
        ledger
        "validation_trace_claim_v1.committed_claim_source_witness_set.mint"
        (plam $ \a -> pcommittedClaimSourceWitnessSet # pat 0 a # pat 1 a)
        claimSourceWitnessSetCases
    , probe
        ledger
        "validation_trace_claim_v1.committed_claim_source_is_authenticated.mint"
        (plam $ \a -> boolOut (pcommittedClaimSourceIsAuthenticated # pat 0 a # pat 1 a))
        claimSourceAuthCases
    , probe
        ledger
        "validation_trace_claim_v1.source_requires_trace.mint"
        (plam $ \a -> boolOut (psourceRequiresTrace (pat 0 a) (pat 1 a)))
        sourceRequiresTraceCases
    , probe
        ledger
        "validation_trace_claim_v1.committed_claim_is_valid.mint"
        (plam $ \a -> boolOut (pcommittedClaimIsValid # pat 0 a # pat 1 a))
        committedClaimIsValidCases
    ]

fieldScanWitnessCases :: [ProbeCase]
fieldScanWitnessCases =
  let ok label c w l ctx fi ii ci ic el =
        ProbeCase
          label
          [B c, B w, B l, B ctx, I fi, I ii, I ci, I ic, I el]
          (Returns (B (encodeFieldScanWitnessModel c w l ctx fi ii ci ic el)))
      bad label fi ii ci ic el =
        ProbeCase
          label
          [B "\x01", B "\x02", B "\x03", B "\x04", I fi, I ii, I ci, I ic, I el]
          Fails
   in [ ok "cost: initial field scan (minimal spend)" minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths goldenContextHeaderA 0 0 0 (-1) 0
      , ok "cost: max field index & multi-byte ints" multiRedeemerCompact multiRedeemerWitnessSet multiRedeemerLengths goldenContextHeaderB 8 65_536 256 1_000_000 131_072
      , ok "empty byte strings & zero ints" "" "" "" "" 0 0 0 0 0
      , ok "64-bit / bignum integers" "\xaa" "\xbb" "\xcc" "\xdd" 4 (2 ^ (64 :: Integer)) (2 ^ (32 :: Integer)) (2 ^ (65 :: Integer)) 255
      , bad "field_index = -1 fails" (-1) 0 0 (-1) 0
      , bad "field_index = 9 fails" 9 0 0 (-1) 0
      , bad "item_index = -1 fails" 0 (-1) 0 (-1) 0
      , bad "chunk_index = -1 fails" 0 0 (-1) (-1) 0
      , bad "item_count = -2 fails" 0 0 0 (-2) 0
      , bad "encoded_length = -1 fails" 0 0 0 (-1) (-1)
      ]

claimEventKeyCases :: [ProbeCase]
claimEventKeyCases =
  let (_, baseWitness, _) = mkNormalClaim minimalSpendTxId minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths
      withKey ek =
        case baseWitness of
          Constr 0 [ver, tsm, Constr 0 [dom, root, phas, cnt, _, val, prf], src] ->
            Constr 0 [ver, tsm, Constr 0 [dom, root, phas, cnt, ek, val, prf], src]
          _ -> error "unexpected witness"
      ekW = eventKeyWithdrawal (outRefD (h32 0x11) 0)
      ekF = eventKeyForced forcedSpendOrderRef
      ekL = eventKeyL2 minimalSpendTxId
      ekD = eventKeyDeposit (outRefD (h32 0x22) 7)
   in [ ProbeCase "cost: L2TransactionEventKey" [withKey ekL] (Returns ekL)
      , ProbeCase "ForcedTransactionEventKey" [withKey ekF] (Returns ekF)
      , ProbeCase "WithdrawalEventKey" [withKey ekW] (Returns ekW)
      , ProbeCase "DepositEventKey" [withKey ekD] (Returns ekD)
      ]

contextArgs :: HeaderSpec -> [Data]
contextArgs h = [I h.hdrExpectedNetworkId, I h.hdrMinFeeA, I h.hdrMinFeeB]

deriveContextCases :: [ProbeCase]
deriveContextCases =
  [ ProbeCase "cost: header_a golden" (headerD headerSpecA : contextArgs headerSpecA) (Returns (B goldenContextHeaderA))
  , ProbeCase "cost: header_b golden" (headerD headerSpecB : contextArgs headerSpecB) (Returns (B goldenContextHeaderB))
  , ProbeCase
      "zero scalars"
      [headerD headerSpecA {hdrEndTime = 0, hdrBlockSlot = 0}, I 0, I 0, I 0]
      (Returns (B (deriveValidationContextCborModel headerSpecA {hdrEndTime = 0, hdrBlockSlot = 0, hdrExpectedNetworkId = 0, hdrMinFeeA = 0, hdrMinFeeB = 0})))
  ]

deriveInitialStateCases :: [ProbeCase]
deriveInitialStateCases =
  let normalCase label hdrSpec txId c w l preRoot =
        let ek = eventKeyL2 txId
            src = normalValidationSourceD (rootMembershipD transactionsV1RootDomain "" "" 1 (B txId) (l2TxSourceD txId c w l) [])
            expected = machineStateD (deriveInitialStateModel hdrSpec ek False txId c w l preRoot)
         in ProbeCase label ([headerD hdrSpec, ek, src, B preRoot] <> contextArgs hdrSpec) (Returns expected)
      forcedCase label hdrSpec preRoot =
        let ek = eventKeyForced forcedSpendOrderRef
            src = forcedValidationSourceD (rootMembershipD forcedTransactionsV1RootDomain "" "" 1 forcedSpendOrderRef (forcedInclusionTxD forcedSpendTxId forcedSpendCompact forcedSpendWitnessSet forcedSpendLengths (Constr 0 [])) [])
            expected = machineStateD (deriveInitialStateModel hdrSpec ek True forcedSpendTxId forcedSpendCompact forcedSpendWitnessSet forcedSpendLengths preRoot)
         in ProbeCase label ([headerD hdrSpec, ek, src, B preRoot] <> contextArgs hdrSpec) (Returns expected)
   in [ normalCase "cost: minimal_spend_a golden" headerSpecA minimalSpendTxId minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths goldenMinimalSpendA_PreRoot
      , normalCase "minimal_spend_b golden" headerSpecB minimalSpendTxId minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths goldenMinimalSpendB_PreRoot
      , normalCase "cost: multi_redeemer_a golden" headerSpecA multiRedeemerTxId multiRedeemerCompact multiRedeemerWitnessSet multiRedeemerLengths goldenMultiRedeemerA_PreRoot
      , normalCase "max_redeemers_field_a golden" headerSpecA maxRedeemersTxId maxRedeemersCompact maxRedeemersWitnessSet maxRedeemersLengths goldenMaxRedeemersA_PreRoot
      , forcedCase "cost: forced_spend_a golden" headerSpecA goldenForcedSpendA_PreRoot
      , forcedCase "forced_spend_b golden" headerSpecB goldenForcedSpendB_PreRoot
      ]

claimStructureCases :: [ProbeCase]
claimStructureCases =
  let (hdrN, witN, _) = mkNormalClaim minimalSpendTxId minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths
      (hdrF2, witF2, _) = mkForcedClaim2
      ekN = eventKeyL2 minimalSpendTxId
      -- Helper to rebuild a claim with mutated fields and valid counted roots
      customClaim ver protoVer tsmKey stepSchema stepIdx stepEk stepPhase etsStepIdx etsPhase =
        let stepVal = transitionStepD stepSchema stepIdx stepEk stepPhase goldenMinimalSpendA_PreRoot (h32 0xaa)
            etsVal = eventToStepValD etsStepIdx etsPhase
            tsPhas = mpfRoot1 (serialiseDataBS (I tsmKey)) (serialiseDataBS stepVal)
            tsRoot = commitCountedRootModel transitionTraceRootDomain tsPhas 1
            etsPhas = mpfRoot1 (serialiseDataBS ekN) (serialiseDataBS etsVal)
            etsRoot = commitCountedRootModel eventToStepRootDomain etsPhas 1
            hdr =
              headerD
                headerSpecA
                  { hdrTraceRoot = tsRoot
                  , hdrEtsRoot = etsRoot
                  , hdrTotalEventCount = 1
                  , hdrTransitionStepCount = 1
                  , hdrProtocolVersion = protoVer
                  }
            tsm = rootMembershipD transitionTraceRootDomain tsRoot tsPhas 1 (I tsmKey) stepVal []
            ets = rootMembershipD eventToStepRootDomain etsRoot etsPhas 1 ekN etsVal []
            src = normalValidationSourceD (rootMembershipD transactionsV1RootDomain "" "" 0 (B "") (l2TxSourceD "" "" "" "") [])
         in [hdr, claimWitnessD ver tsm ets src]
   in [ ProbeCase "cost: valid normal claim (1-element MPF)" [hdrN, witN] (Returns (boolD True))
      , ProbeCase "cost: valid forced claim (2-element MPF)" [hdrF2, witF2] (Returns (boolD True))
      , ProbeCase "wrong claim version = 0" (customClaim 0 1 0 1 0 ekN 2 0 2) (Returns (boolD False))
      , ProbeCase "wrong claim version = 2" (customClaim 2 1 0 1 0 ekN 2 0 2) (Returns (boolD False))
      , ProbeCase "wrong header protocol_version = 0" (customClaim 1 0 0 1 0 ekN 2 0 2) (Returns (boolD False))
      , ProbeCase "transition_step key /= step_index" (customClaim 1 1 0 1 1 ekN 2 0 2) (Returns (boolD False))
      , ProbeCase "transition_step key < 0" (customClaim 1 1 (-1) 1 (-1) ekN 2 (-1) 2) (Returns (boolD False))
      , ProbeCase "transition_step key >= count" (customClaim 1 1 1 1 1 ekN 2 1 2) (Returns (boolD False))
      , ProbeCase "transition_step schema_version /= 1" (customClaim 1 1 0 2 0 ekN 2 0 2) (Returns (boolD False))
      , ProbeCase "tsm.key /= event_to_step.step_index" (customClaim 1 1 0 1 0 ekN 2 1 2) (Returns (boolD False))
      , ProbeCase "transition_step.event_key /= event_key" (customClaim 1 1 0 1 0 (eventKeyL2 multiRedeemerTxId) 2 0 2) (Returns (boolD False))
      , ProbeCase "transition_step.phase /= phase_for_event_key" (customClaim 1 1 0 1 0 ekN 1 0 1) (Returns (boolD False))
      , ProbeCase "transition_step.phase /= event_to_step.phase" (customClaim 1 1 0 1 0 ekN 2 0 3) (Returns (boolD False))
      , ProbeCase "mismatched transition_trace_root" [headerD headerSpecA, witN] (Returns (boolD False))
      , ProbeCase "mismatched event_to_step_root" [hdrN, witF2] (Returns (boolD False))
      ]

-- | Shared source-authentication scenarios tested against both
-- @committed_claim_source_witness_set@ and @committed_claim_source_is_authenticated@.
sourceAuthVectors :: [(String, Data, Data, Maybe Data)]
sourceAuthVectors =
  let (hdrN, witN, wsN) = mkNormalClaim minimalSpendTxId minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths
      (hdrM, witM, wsM) = mkNormalClaim multiRedeemerTxId multiRedeemerCompact multiRedeemerWitnessSet multiRedeemerLengths
      (hdrF, witF, wsF) = mkForcedClaim2
      -- Normal source with validity_code = 1 (TxIsInvalid)
      (hdrInvVal, witInvVal, _) = mkNormalClaim minimalSpendTxId minimalSpendCompactInvalidValidity minimalSpendWitnessSet minimalSpendLengths
      -- Normal source where membership.key /= membership.value.tx_id (but compact matches event_key)
      (hdrKeyMismatch, witKeyMismatch) =
        let badKey = h32 0x77
            ek = eventKeyL2 minimalSpendTxId
            srcVal = l2TxSourceD minimalSpendTxId minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths
            srcPhas = mpfRoot1 badKey (serialiseDataBS srcVal)
            srcRoot = commitCountedRootModel transactionsV1RootDomain srcPhas 1
            hdr = headerD headerSpecA {hdrTxsRoot = srcRoot, hdrL2Count = 1}
            ets = rootMembershipD eventToStepRootDomain "" "" 1 ek (eventToStepValD 0 2) []
            src = normalValidationSourceD (rootMembershipD transactionsV1RootDomain srcRoot srcPhas 1 (B badKey) srcVal [])
            dummyTsm = rootMembershipD transitionTraceRootDomain "" "" 0 (I 0) (transitionStepD 1 0 ek 2 zero32 zero32) []
         in (hdr, claimWitnessD 1 dummyTsm ets src)
      -- Normal source where membership.value.tx_id /= event_key.tx_id (compact still matches event_key!)
      (hdrValTxIdMismatch, witValTxIdMismatch) =
        let otherTxId = h32 0x88
            ek = eventKeyL2 minimalSpendTxId
            srcVal = l2TxSourceD otherTxId minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths
            srcPhas = mpfRoot1 otherTxId (serialiseDataBS srcVal)
            srcRoot = commitCountedRootModel transactionsV1RootDomain srcPhas 1
            hdr = headerD headerSpecA {hdrTxsRoot = srcRoot, hdrL2Count = 1}
            ets = rootMembershipD eventToStepRootDomain "" "" 1 ek (eventToStepValD 0 2) []
            src = normalValidationSourceD (rootMembershipD transactionsV1RootDomain srcRoot srcPhas 1 (B otherTxId) srcVal [])
            dummyTsm = rootMembershipD transitionTraceRootDomain "" "" 0 (I 0) (transitionStepD 1 0 ek 2 zero32 zero32) []
         in (hdr, claimWitnessD 1 dummyTsm ets src)
      -- Forced source with wrong tx_order_id in event_key
      (hdrForcedOrderMismatch, witForcedOrderMismatch) =
        let otherRef = outRefD (h32 0x99) 9
            ek = eventKeyForced otherRef
            forcedVal = forcedInclusionTxD forcedSpendTxId forcedSpendCompact forcedSpendWitnessSet forcedSpendLengths (Constr 0 [])
            fPhas = mpfRoot1 (serialiseDataBS forcedSpendOrderRef) (serialiseDataBS forcedVal)
            fRoot = commitCountedRootModel forcedTransactionsV1RootDomain fPhas 1
            hdr = headerD headerSpecA {hdrForcedRoot = fRoot, hdrForcedCount = 1}
            ets = rootMembershipD eventToStepRootDomain "" "" 1 ek (eventToStepValD 0 1) []
            src = forcedValidationSourceD (rootMembershipD forcedTransactionsV1RootDomain fRoot fPhas 1 forcedSpendOrderRef forcedVal [])
            dummyTsm = rootMembershipD transitionTraceRootDomain "" "" 0 (I 0) (transitionStepD 1 0 ek 1 zero32 zero32) []
         in (hdr, claimWitnessD 1 dummyTsm ets src)
   in [ ("cost: valid normal minimal_spend", hdrN, witN, Just wsN)
      , ("cost: valid normal multi_redeemer", hdrM, witM, Just wsM)
      , ("cost: valid forced_spend", hdrF, witF, Just wsF)
      , ("normal validity_code = 1 (TxIsInvalid) rejected", hdrInvVal, witInvVal, Nothing)
      , ("normal wrong header transactions_root", headerD headerSpecA, witN, Nothing)
      , ("normal membership.key /= value.tx_id", hdrKeyMismatch, witKeyMismatch, Nothing)
      , ("normal value.tx_id /= event_key.tx_id", hdrValTxIdMismatch, witValTxIdMismatch, Nothing)
      , ("forced wrong header forced_transactions_root", headerD headerSpecA, witF, Nothing)
      , ("forced membership.key /= event_key.tx_order_id", hdrForcedOrderMismatch, witForcedOrderMismatch, Nothing)
      ]

sourceAuthFailVectors :: [(String, Data, Data)]
sourceAuthFailVectors =
  let (hdrN, witN, _) = mkNormalClaim minimalSpendTxId minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths
      (hdrF, witF, _) = mkForcedClaim2
      swapEventKey newEk wit = case wit of
        Constr 0 [ver, tsm, Constr 0 [dom, root, phas, cnt, _, val, prf], src] ->
          Constr 0 [ver, tsm, Constr 0 [dom, root, phas, cnt, newEk, val, prf], src]
        _ -> error "unexpected witness"
      -- Corrupted compact_cbor on a header with wrong root (verifies proof source runs BEFORE membership!)
      corruptNormal =
        let ek = eventKeyL2 minimalSpendTxId
            srcVal = l2TxSourceD minimalSpendTxId "\x00\x01" minimalSpendWitnessSet minimalSpendLengths
            ets = rootMembershipD eventToStepRootDomain "" "" 1 ek (eventToStepValD 0 2) []
            src = normalValidationSourceD (rootMembershipD transactionsV1RootDomain "" "" 1 (B minimalSpendTxId) srcVal [])
            dummyTsm = rootMembershipD transitionTraceRootDomain "" "" 0 (I 0) (transitionStepD 1 0 ek 2 zero32 zero32) []
         in claimWitnessD 1 dummyTsm ets src
      corruptForced =
        let ek = eventKeyForced forcedSpendOrderRef
            fVal = forcedInclusionTxD forcedSpendTxId "\x00\x01" forcedSpendWitnessSet forcedSpendLengths (Constr 0 [])
            ets = rootMembershipD eventToStepRootDomain "" "" 1 ek (eventToStepValD 0 1) []
            src = forcedValidationSourceD (rootMembershipD forcedTransactionsV1RootDomain "" "" 1 forcedSpendOrderRef fVal [])
            dummyTsm = rootMembershipD transitionTraceRootDomain "" "" 0 (I 0) (transitionStepD 1 0 ek 1 zero32 zero32) []
         in claimWitnessD 1 dummyTsm ets src
   in [ ("normal source with forced event_key fails", hdrN, swapEventKey (eventKeyForced forcedSpendOrderRef) witN)
      , ("forced source with L2 event_key fails", hdrF, swapEventKey (eventKeyL2 minimalSpendTxId) witF)
      , ("corrupt normal compact_cbor fails even with empty root", headerD headerSpecA, corruptNormal)
      , ("corrupt forced compact_cbor fails even with empty root", headerD headerSpecA, corruptForced)
      ]

claimSourceWitnessSetCases :: [ProbeCase]
claimSourceWitnessSetCases =
  [ProbeCase lbl [hdr, wit] (Returns (optD mWs)) | (lbl, hdr, wit, mWs) <- sourceAuthVectors]
    <> [ProbeCase lbl [hdr, wit] Fails | (lbl, hdr, wit) <- sourceAuthFailVectors]

claimSourceAuthCases :: [ProbeCase]
claimSourceAuthCases =
  [ProbeCase lbl [hdr, wit] (Returns (boolD (maybe False (const True) mWs))) | (lbl, hdr, wit, mWs) <- sourceAuthVectors]
    <> [ProbeCase lbl [hdr, wit] Fails | (lbl, hdr, wit) <- sourceAuthFailVectors]

sourceRequiresTraceCases :: [ProbeCase]
sourceRequiresTraceCases =
  let normalSrc = normalValidationSourceD (rootMembershipD transactionsV1RootDomain "" "" 1 (B minimalSpendTxId) (l2TxSourceD minimalSpendTxId minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths) [])
      forcedSrc = forcedValidationSourceD (rootMembershipD forcedTransactionsV1RootDomain "" "" 1 forcedSpendOrderRef (forcedInclusionTxD forcedSpendTxId forcedSpendCompact forcedSpendWitnessSet forcedSpendLengths (Constr 0 [])) [])
      wsEmpty = witnessSetDataOf minimalSpendWitnessSet
      wsNonEmpty = witnessSetDataOf multiRedeemerWitnessSet
   in [ ProbeCase "cost: normal with empty redeemers -> False" [normalSrc, wsEmpty] (Returns (boolD (sourceRequiresTraceModel False emptyFieldCommitment)))
      , ProbeCase "cost: normal with non-empty redeemers -> True" [normalSrc, wsNonEmpty] (Returns (boolD (sourceRequiresTraceModel False (h32 0x16))))
      , ProbeCase "cost: forced with empty redeemers -> False" [forcedSrc, wsEmpty] (Returns (boolD (sourceRequiresTraceModel True emptyFieldCommitment)))
      , ProbeCase "forced with non-empty redeemers -> False (R-DESC)" [forcedSrc, wsNonEmpty] (Returns (boolD (sourceRequiresTraceModel True (h32 0x16))))
      ]

committedClaimIsValidCases :: [ProbeCase]
committedClaimIsValidCases =
  let (hdrN, witN, _) = mkNormalClaim minimalSpendTxId minimalSpendCompact minimalSpendWitnessSet minimalSpendLengths
      (hdrF, witF, _) = mkForcedClaim2
      (hdrInvVal, witInvVal, _) = mkNormalClaim minimalSpendTxId minimalSpendCompactInvalidValidity minimalSpendWitnessSet minimalSpendLengths
      -- Short-circuit check: invalid structure (version = 0) with malformed source MUST return False, NOT fail
      badStructBadSource = case witN of
        Constr 0 [_, tsm, ets, _] ->
          let badSrc = normalValidationSourceD (rootMembershipD transactionsV1RootDomain "" "" 1 (B minimalSpendTxId) (l2TxSourceD minimalSpendTxId "\x00" "" "") [])
           in claimWitnessD 0 tsm ets badSrc
        _ -> error "unexpected witness"
   in [ ProbeCase "cost: valid normal claim" [hdrN, witN] (Returns (boolD True))
      , ProbeCase "cost: valid forced claim (depth-1 MPF)" [hdrF, witF] (Returns (boolD True))
      , ProbeCase "valid structure, TxIsInvalid normal source -> False" [hdrInvVal, witInvVal] (Returns (boolD False))
      , ProbeCase "invalid structure short-circuits before malformed source" [hdrN, badStructBadSource] (Returns (boolD False))
      ]

-- 2. Validation case pure probes (validation_trace_case_v1) -------------------

casePureProbes :: Ledger -> TestTree
casePureProbes ledger =
  testGroup
    "validation_trace_case_v1 (pure)"
    [ probe
        ledger
        "validation_trace_case_v1.case_nft_name.mint"
        (plam $ \a -> bsOut (pcaseNftName # str 0 a # pat 1 a # pat 2 a))
        caseNftNameCases
    , probe
        ledger
        "validation_trace_case_v1.bond_marker_name.mint"
        (plam $ \a -> bsOut (pbondMarkerName (str 0 a)))
        bondMarkerNameCases
    , probe
        ledger
        "validation_trace_case_v1.thread_token_name.mint"
        (plam $ \a -> bsOut (pthreadTokenName (str 0 a) (str 1 a)))
        threadTokenNameCases
    , probe
        ledger
        "validation_trace_case_v1.receipt_token_name.mint"
        (plam $ \a -> bsOut (preceiptTokenName (str 0 a) (str 1 a)))
        threadTokenNameCases
    , probe
        ledger
        "validation_trace_case_v1.defense_deadline.mint"
        (plam $ \a -> intOut (pdefenseDeadline preprodTesting (pat 0 a)))
        defenseDeadlineCases
    , probe
        ledger
        "validation_trace_case_v1.open_case.mint"
        (plam $ \a -> popenCase # pat 0 a # pat 1 a # pat 2 a # pat 3 a # pat 4 a # pat 5 a # pat 6 a # pat 7 a)
        openCaseCases
    , probe
        ledger
        "validation_trace_case_v1.defense_is_valid.mint"
        (plam $ \a -> boolOut (pdefenseIsValid # pat 0 a # str 1 a # pat 2 a # pat 3 a))
        defenseIsValidCases
    , probe
        ledger
        "validation_trace_case_v1.defend.mint"
        (plam $ \a -> pdefend # pat 0 a # str 1 a # (pasList # pat 2 a))
        defendCases
    , probe
        ledger
        "validation_trace_case_v1.open_thread.mint"
        (plam $ \a -> popenThread preprodTesting # pat 0 a # pat 1 a # pat 2 a # pat 3 a # pat 4 a # int 5 a # pat 6 a)
        openThreadCases
    , probe
        ledger
        "validation_trace_case_v1.close_thread.mint"
        (plam $ \a -> pcloseThread # pat 0 a # pat 1 a)
        closeThreadCases
    , probe
        ledger
        "validation_trace_case_v1.lost_defense_receipt.mint"
        (plam $ \a -> plostDefenseReceipt # pat 0 a # pat 1 a # pat 2 a # pat 3 a)
        lostDefenseReceiptCases
    , probe
        ledger
        "validation_trace_case_v1.thread_leftover_address.mint"
        (plam $ \a -> pthreadLeftoverAddress preprodTesting # pat 0 a # pat 1 a # pat 2 a)
        threadLeftoverAddressCases
    , probe
        ledger
        "validation_trace_case_v1.case_can_close.mint"
        (plam $ \a -> boolOut (pcaseCanClose preprodTesting # pat 0 a # int 1 a))
        caseCanCloseCases
    , probe
        ledger
        "validation_trace_case_v1.case_outcome.mint"
        (plam $ \a -> pcaseOutcome (pat 0 a))
        caseOutcomeCases
    , probe
        ledger
        "validation_trace_case_v1.challenger_bond_address.mint"
        (plam $ \a -> pchallengerBondAddress preprodTesting # pat 0 a)
        challengerBondAddressCases
    ]

sampleCase :: CaseSpec
sampleCase =
  openCaseSpec
    (h28 0xaa)
    (eventKeyL2 (h32 0xaa))
    (h32 0xbb)
    1
    (h32 0xdd)
    (h28 0x33)
    (h32 0xcc)
    1_000_000

caseNftNameCases :: [ProbeCase]
caseNftNameCases =
  let ekL = eventKeyL2 (h32 0xaa)
      ekF = eventKeyForced forcedSpendOrderRef
      ref0 = outRefD (h32 0xcc) 0
      ref1 = outRefD (h32 0xcc) 42
   in [ ProbeCase "cost: L2 event key" [B (h28 0xaa), ekL, ref0] (Returns (B (caseNftNameModel (h28 0xaa) ekL ref0)))
      , ProbeCase "forced event key" [B (h28 0xbb), ekF, ref1] (Returns (B (caseNftNameModel (h28 0xbb) ekF ref1)))
      , ProbeCase "27-byte header hash fails" [B (BS.replicate 27 0xaa), ekL, ref0] Fails
      , ProbeCase "29-byte header hash fails" [B (BS.replicate 29 0xaa), ekL, ref0] Fails
      ]

bondMarkerNameCases :: [ProbeCase]
bondMarkerNameCases =
  [ ProbeCase "cost: valid 32-byte case_id" [B (h32 0xcd)] (Returns (B (bondMarkerNameModel (h32 0xcd))))
  , ProbeCase "all-zero 32-byte case_id" [B zero32] (Returns (B (bondMarkerNameModel zero32)))
  , ProbeCase "31-byte case_id fails" [B (BS.replicate 31 0xcd)] Fails
  , ProbeCase "33-byte case_id fails" [B (BS.replicate 33 0xcd)] Fails
  ]

threadTokenNameCases :: [ProbeCase]
threadTokenNameCases =
  [ ProbeCase "cost: valid case_id + vkh" [B (h32 0xcd), B (h28 0x11)] (Returns (B (threadTokenNameModel (h32 0xcd) (h28 0x11))))
  , ProbeCase "31-byte case_id fails" [B (BS.replicate 31 0xcd), B (h28 0x11)] Fails
  , ProbeCase "33-byte case_id fails" [B (BS.replicate 33 0xcd), B (h28 0x11)] Fails
  , ProbeCase "27-byte vkh fails" [B (h32 0xcd), B (BS.replicate 27 0x11)] Fails
  , ProbeCase "29-byte vkh fails" [B (h32 0xcd), B (BS.replicate 29 0x11)] Fails
  ]

defenseDeadlineCases :: [ProbeCase]
defenseDeadlineCases =
  [ ProbeCase "cost: started_at = 1_000_000" [caseD sampleCase] (Returns (I (defenseDeadlineModel sampleCase)))
  , ProbeCase "started_at = 0" [caseD sampleCase {csStartedAt = 0}] (Returns (I (defenseDeadlineModel sampleCase {csStartedAt = 0})))
  , ProbeCase "large posix timestamp" [caseD sampleCase {csStartedAt = 1_767_225_600_000}] (Returns (I (defenseDeadlineModel sampleCase {csStartedAt = 1_767_225_600_000})))
  ]

openCaseCases :: [ProbeCase]
openCaseCases =
  let ek = eventKeyL2 (h32 0xaa)
   in [ ProbeCase
          "cost: valid open_case"
          [B (h28 0xaa), ek, B (h32 0xbb), I 10, B (h32 0xdd), B (h28 0x33), B (h32 0xcc), I 1_000_000]
          (Returns (openCaseModel (h28 0xaa) ek (h32 0xbb) 10 (h32 0xdd) (h28 0x33) (h32 0xcc) 1_000_000))
      , ProbeCase
          "source_time_upper = 0 boundary"
          [B (h28 0xbb), eventKeyForced forcedSpendOrderRef, B (h32 0x11), I 1, B (h32 0x22), B (h28 0x44), B (h32 0x55), I 0]
          (Returns (openCaseModel (h28 0xbb) (eventKeyForced forcedSpendOrderRef) (h32 0x11) 1 (h32 0x22) (h28 0x44) (h32 0x55) 0))
      , ProbeCase
          "27-byte fraud_prover fails"
          [B (h28 0xaa), ek, B (h32 0xbb), I 1, B (h32 0xdd), B (BS.replicate 27 0x33), B (h32 0xcc), I 0]
          Fails
      , ProbeCase
          "29-byte fraud_prover fails"
          [B (h28 0xaa), ek, B (h32 0xbb), I 1, B (h32 0xdd), B (BS.replicate 29 0x33), B (h32 0xcc), I 0]
          Fails
      , ProbeCase
          "negative source_time_upper fails"
          [B (h28 0xaa), ek, B (h32 0xbb), I 1, B (h32 0xdd), B (h28 0x33), B (h32 0xcc), I (-1)]
          Fails
      ]

defenseIsValidCases :: [ProbeCase]
defenseIsValidCases =
  let initSt = defaultStateSpec phaseCanonicalDecode verdictPending
      accSt = defaultStateSpec phaseTerminal verdictAccepted
      rejSt = defaultStateSpec phaseTerminal verdictRejected
      pendTermSt = defaultStateSpec phaseTerminal verdictPending
      midSt = defaultStateSpec phaseCek verdictPending
      malformedSt = accSt {msVersion = 99} -- fails hash_machine_state!
      initH = hashMachineStateModel initSt
      mk1 st =
        let h = hashMachineStateModel st
            root = buildTraceRoot [initH, h]
            prf = buildTraceProof [initH, h] 1
         in (root, prf)
      (accRoot1, accPrf1) = mk1 accSt
      (rejRoot1, rejPrf1) = mk1 rejSt
      (ptRoot1, ptPrf1) = mk1 pendTermSt
      (midRoot1, midPrf1) = mk1 midSt
      -- Depth-2 trace (step_count = 3)
      h0 = initH
      h1 = hashMachineStateModel midSt
      h2 = hashMachineStateModel midSt {msProgramCounter = 1}
      h3 = hashMachineStateModel accSt {msProgramCounter = 3}
      root3 = buildTraceRoot [h0, h1, h2, h3]
      prf3 = buildTraceProof [h0, h1, h2, h3] 3
      case3 = sampleCase {csStepCount = 3}
   in [ ProbeCase "cost: valid Terminal Accepted (step_count=1)" [caseD sampleCase, B accRoot1, machineStateD accSt, accPrf1] (Returns (boolD True))
      , ProbeCase "cost: valid mid-trace Cek Pending (step_count=1)" [caseD sampleCase, B midRoot1, machineStateD midSt, midPrf1] (Returns (boolD True))
      , ProbeCase "cost: valid Terminal Accepted (step_count=3)" [caseD case3, B root3, machineStateD accSt {msProgramCounter = 3}, prf3] (Returns (boolD True))
      , ProbeCase "Terminal Rejected refused" [caseD sampleCase, B rejRoot1, machineStateD rejSt, rejPrf1] (Returns (boolD False))
      , ProbeCase "Terminal Pending refused" [caseD sampleCase, B ptRoot1, machineStateD pendTermSt, ptPrf1] (Returns (boolD False))
      , ProbeCase "wrong defender_root refused" [caseD sampleCase, B (h32 0xee), machineStateD accSt, accPrf1] (Returns (boolD False))
      , ProbeCase "wrong proof state_hash refused" [caseD sampleCase, B accRoot1, machineStateD midSt, accPrf1] (Returns (boolD False))
      , ProbeCase "wrong proof state_index refused" [caseD sampleCase {csStepCount = 2}, B accRoot1, machineStateD accSt, accPrf1] (Returns (boolD False))
      , -- Critical lazy-let test: state_index /= step_count returns False WITHOUT hashing malformed defender_state!
        ProbeCase "lazy let: mismatched index skips malformed state hash" [caseD sampleCase {csStepCount = 2}, B accRoot1, machineStateD malformedSt, accPrf1] (Returns (boolD False))
      , ProbeCase "matching index with malformed state fails in hash_machine_state" [caseD sampleCase, B accRoot1, machineStateD malformedSt, accPrf1] Fails
      ]

defendCases :: [ProbeCase]
defendCases =
  let vkh1 = h28 0x11
      vkh2 = h28 0x22
      root1 = mpfRoot1 vkh1 vkh1
      (root2, _p1, _p2) = mpfRoot2 (vkh1, vkh1) (vkh2, vkh2)
      caseAfter1 = sampleCase {csOpenThreads = 1, csDefendersRoot = root1}
      insertVkh2Proof = [mpfLeafStep vkh1 vkh1 vkh2]
   in [ ProbeCase "cost: first defender into empty trie" [caseD sampleCase, B vkh1, List []] (Returns (defendModel sampleCase root1))
      , ProbeCase "cost: second defender with Leaf proof" [caseD caseAfter1, B vkh2, List insertVkh2Proof] (Returns (defendModel caseAfter1 root2))
      , ProbeCase "duplicate defender already in trie -> None" [caseD caseAfter1, B vkh1, List []] (Returns (optD Nothing))
      , ProbeCase "wrong proof for second defender -> None" [caseD caseAfter1, B vkh2, List []] (Returns (optD Nothing))
      , ProbeCase "27-byte defender_vkh fails" [caseD sampleCase, B (BS.replicate 27 0x11), List []] Fails
      , ProbeCase "29-byte defender_vkh fails" [caseD sampleCase, B (BS.replicate 29 0x11), List []] Fails
      ]

openThreadCases :: [ProbeCase]
openThreadCases =
  let cid = h32 0xcd
      vkh = h28 0x11
      dRoot = h32 0xee
      dHigh = h32 0xff
      c1 = sampleCase {csStepCount = 1}
      c2 = sampleCase {csStepCount = 2}
      c15 = sampleCase {csStepCount = 15}
      clock = preprodTesting.disputeSideClockMilliseconds
   in [ ProbeCase
          "cost: step_count = 1 (ReadyForOneStep)"
          [caseD c1, B cid, B vkh, B dRoot, B dHigh, I (c1.csStartedAt + 5_000), I (c1.csStartedAt + 15_000)]
          (Returns (openThreadModel c1 cid vkh dRoot dHigh (c1.csStartedAt + 5_000) (c1.csStartedAt + 15_000)))
      , ProbeCase
          "cost: step_count = 15 (AwaitingOperator midpoint=7)"
          [caseD c15, B cid, B vkh, B dRoot, B dHigh, I (c15.csStartedAt + 123_456), I (c15.csStartedAt + 130_000)]
          (Returns (openThreadModel c15 cid vkh dRoot dHigh (c15.csStartedAt + 123_456) (c15.csStartedAt + 130_000)))
      , ProbeCase
          "step_count = 2, defense_time_lower < started_at (0 charge)"
          [caseD c2, B cid, B vkh, B dRoot, B dHigh, I (c2.csStartedAt - 10_000), I (c2.csStartedAt + 5_000)]
          (Returns (openThreadModel c2 cid vkh dRoot dHigh (c2.csStartedAt - 10_000) (c2.csStartedAt + 5_000)))
      , ProbeCase
          "exact clock exhaustion succeeds (0 remaining)"
          [caseD c1, B cid, B vkh, B dRoot, B dHigh, I (c1.csStartedAt + clock), I (c1.csStartedAt + clock + 10_000)]
          (Returns (openThreadModel c1 cid vkh dRoot dHigh (c1.csStartedAt + clock) (c1.csStartedAt + clock + 10_000)))
      , ProbeCase
          "clock overrun by 1ms fails"
          [caseD c1, B cid, B vkh, B dRoot, B dHigh, I (c1.csStartedAt + clock + 1), I (c1.csStartedAt + clock + 10_000)]
          Fails
      ]

closeThreadCases :: [ProbeCase]
closeThreadCases =
  let c1 = sampleCase {csOpenThreads = 1}
      c3WithNeither = sampleCase {csOpenThreads = 3, csNeitherClaimValid = True}
   in [ ProbeCase "cost: DefenderWins" [caseD c1, Constr winnerDefenderWins []] (Returns (closeThreadModel c1 winnerDefenderWins))
      , ProbeCase "cost: ChallengerWins" [caseD c1, Constr winnerChallengerWins []] (Returns (closeThreadModel c1 winnerChallengerWins))
      , ProbeCase "cost: NeitherClaimValid" [caseD c1, Constr winnerNeitherClaimValid []] (Returns (closeThreadModel c1 winnerNeitherClaimValid))
      , ProbeCase "DefenderWins preserves prior neither_claim_valid" [caseD c3WithNeither, Constr winnerDefenderWins []] (Returns (closeThreadModel c3WithNeither winnerDefenderWins))
      , ProbeCase "open_threads = 0 fails" [caseD sampleCase, Constr winnerChallengerWins []] Fails
      , ProbeCase "open_threads = -1 fails" [caseD sampleCase {csOpenThreads = -1}, Constr winnerDefenderWins []] Fails
      ]

lostDefenseReceiptCases :: [ProbeCase]
lostDefenseReceiptCases =
  let cid = h32 0xcd
      vkh = h28 0x11
   in [ ProbeCase "cost: DefenderWins -> None" [caseD sampleCase, B cid, B vkh, Constr winnerDefenderWins []] (Returns (lostDefenseReceiptModel sampleCase cid vkh winnerDefenderWins))
      , ProbeCase "cost: ChallengerWins -> Some" [caseD sampleCase, B cid, B vkh, Constr winnerChallengerWins []] (Returns (lostDefenseReceiptModel sampleCase cid vkh winnerChallengerWins))
      , ProbeCase "cost: NeitherClaimValid -> Some" [caseD sampleCase, B cid, B vkh, Constr winnerNeitherClaimValid []] (Returns (lostDefenseReceiptModel sampleCase cid vkh winnerNeitherClaimValid))
      ]

threadLeftoverAddressCases :: [ProbeCase]
threadLeftoverAddressCases =
  let vkh = h28 0x11
   in [ ProbeCase "cost: DefenderWins -> defender" [caseD sampleCase, B vkh, Constr winnerDefenderWins []] (Returns (threadLeftoverAddressModel sampleCase vkh winnerDefenderWins))
      , ProbeCase "cost: ChallengerWins -> bounty_claimant" [caseD sampleCase, B vkh, Constr winnerChallengerWins []] (Returns (threadLeftoverAddressModel sampleCase vkh winnerChallengerWins))
      , ProbeCase "cost: NeitherClaimValid -> treasury" [caseD sampleCase, B vkh, Constr winnerNeitherClaimValid []] (Returns (threadLeftoverAddressModel sampleCase vkh winnerNeitherClaimValid))
      ]

caseCanCloseCases :: [ProbeCase]
caseCanCloseCases =
  let deadline = defenseDeadlineModel sampleCase
      maxEnd = sampleCase.csStartedAt + maxDisputeDurationMilliseconds preprodTesting
      cDefWon = sampleCase {csDefenderWon = True}
      cOpen = sampleCase {csOpenThreads = 1, csDefenderWon = True}
   in [ ProbeCase "cost: 0 open, defender_won -> early True" [caseD cDefWon, I 0] (Returns (boolD (caseCanCloseModel cDefWon 0)))
      , ProbeCase "0 open, no win, at exact deadline -> False" [caseD sampleCase, I deadline] (Returns (boolD (caseCanCloseModel sampleCase deadline)))
      , ProbeCase "cost: 0 open, no win, past deadline -> True" [caseD sampleCase, I (deadline + 1)] (Returns (boolD (caseCanCloseModel sampleCase (deadline + 1))))
      , ProbeCase "1 open (even with defender_won), at max_duration -> False" [caseD cOpen, I maxEnd] (Returns (boolD (caseCanCloseModel cOpen maxEnd)))
      , ProbeCase "cost: 1 open, past max_duration -> True" [caseD cOpen, I (maxEnd + 1)] (Returns (boolD (caseCanCloseModel cOpen (maxEnd + 1))))
      ]

caseOutcomeCases :: [ProbeCase]
caseOutcomeCases =
  [ ProbeCase "cost: Convicted" [caseD sampleCase] (Returns (caseOutcomeModel sampleCase))
  , ProbeCase "cost: DefenderWon (flag)" [caseD sampleCase {csDefenderWon = True}] (Returns (caseOutcomeModel sampleCase {csDefenderWon = True}))
  , ProbeCase "DefenderWon (open_threads > 0)" [caseD sampleCase {csOpenThreads = 2}] (Returns (caseOutcomeModel sampleCase {csOpenThreads = 2}))
  , ProbeCase "cost: NoValidClaim" [caseD sampleCase {csNeitherClaimValid = True}] (Returns (caseOutcomeModel sampleCase {csNeitherClaimValid = True}))
  , ProbeCase "DefenderWon overrides NoValidClaim" [caseD sampleCase {csDefenderWon = True, csNeitherClaimValid = True}] (Returns (caseOutcomeModel sampleCase {csDefenderWon = True, csNeitherClaimValid = True}))
  , ProbeCase "open_threads > 0 overrides NoValidClaim" [caseD sampleCase {csOpenThreads = 1, csNeitherClaimValid = True}] (Returns (caseOutcomeModel sampleCase {csOpenThreads = 1, csNeitherClaimValid = True}))
  ]

challengerBondAddressCases :: [ProbeCase]
challengerBondAddressCases =
  [ ProbeCase "cost: Convicted -> bounty_claimant" [caseD sampleCase] (Returns (challengerBondAddressModel sampleCase))
  , ProbeCase "cost: DefenderWon -> treasury" [caseD sampleCase {csDefenderWon = True}] (Returns (challengerBondAddressModel sampleCase {csDefenderWon = True}))
  , ProbeCase "open_threads > 0 -> treasury" [caseD sampleCase {csOpenThreads = 1}] (Returns (challengerBondAddressModel sampleCase {csOpenThreads = 1}))
  , ProbeCase "cost: NoValidClaim -> treasury" [caseD sampleCase {csNeitherClaimValid = True}] (Returns (challengerBondAddressModel sampleCase {csNeitherClaimValid = True}))
  ]

-- 3. Case config, hub, and dispute bond tx-context probes ---------------------

caseTxProbes :: Ledger -> TestTree
caseTxProbes ledger =
  testGroup
    "validation_trace_case_v1 (tx context)"
    [ probeWith
        ledger
        "validation_trace_case_v1.get_config.mint"
        (ofTransaction $ \tx a -> pgetConfig # (pasList # pat txReferenceInputs tx) # str 0 a)
        getConfigCases
    , probeWith
        ledger
        "validation_trace_case_v1.hub_active_operators.mint"
        (ofTransaction $ \tx a -> bsOut (phubActiveOperators # (pasList # pat txReferenceInputs tx) # str 0 a))
        hubActiveOperatorsCases
    , probeWith
        ledger
        "validation_trace_case_v1.hub_fraud_proof.mint"
        ( ofTransaction $ \tx a ->
            phubFraudProof (pasList # pat txReferenceInputs tx) (str 0 a) $ \pol addr ->
              pconstrOf 0 [pforgetData (pdata pol), addr]
        )
        hubFraudProofCases
    , probeWith
        ledger
        "validation_trace_case_v1.dispute_bond_spend.mint"
        ( ofTransaction $ \tx a ->
            boolOut (pdisputeBondSpend # str 0 a # pat 1 a # pat 2 a # pat 3 a # tx)
        )
        disputeBondSpendCases
    ]

getConfigCases :: [(ProbeCase, Tx -> Tx)]
getConfigCases =
  let cfgPol = h28 0xc1
      otherPol = h28 0xc2
      cfgDatum = caseConfigD [h28 0x01, h28 0x02, h28 0x03, h28 0x04, h28 0x05, h28 0x06, h28 0x07]
      decoyRef = mkIn (h32 0x01) 0 (mkTxOut (scriptCred otherPol) (Just (I 99)) [(otherPol, configAssetName, 1)])
      qty2Ref = mkIn (h32 0x02) 0 (mkTxOut (scriptCred cfgPol) (Just cfgDatum) [(cfgPol, configAssetName, 2)])
      goodRef = mkIn (h32 0x03) 0 (mkTxOut (scriptCred cfgPol) (Just cfgDatum) [(cfgPol, configAssetName, 1)])
      noDatumRef = mkIn (h32 0x04) 0 (mkTxOut (scriptCred cfgPol) Nothing [(cfgPol, configAssetName, 1)])
      badTagRef = mkIn (h32 0x05) 0 (mkTxOut (scriptCred cfgPol) (Just (Constr 1 (B . h28 <$> [1 .. 7]))) [(cfgPol, configAssetName, 1)])
      badLenRef = mkIn (h32 0x06) 0 (mkTxOut (scriptCred cfgPol) (Just (caseConfigD (h28 <$> [1 .. 6]))) [(cfgPol, configAssetName, 1)])
      badFieldRef = mkIn (h32 0x07) 0 (mkTxOut (scriptCred cfgPol) (Just (Constr 0 [B (h28 1), I 2, B (h28 3), B (h28 4), B (h28 5), B (h28 6), B (h28 7)])) [(cfgPol, configAssetName, 1)])
      withRefs rs tx = tx {referenceInputs = rs}
   in [ (ProbeCase "cost: single ref input" [B cfgPol] (Returns cfgDatum), withRefs [goodRef])
      , (ProbeCase "cost: after decoy + qty2 refs" [B cfgPol] (Returns cfgDatum), withRefs [decoyRef, qty2Ref, goodRef])
      , (ProbeCase "missing config NFT fails" [B cfgPol] Fails, withRefs [decoyRef, qty2Ref])
      , (ProbeCase "NoDatum on config ref fails" [B cfgPol] Fails, withRefs [noDatumRef])
      , (ProbeCase "malformed CaseConfigV1 tag fails" [B cfgPol] Fails, withRefs [badTagRef])
      , (ProbeCase "malformed CaseConfigV1 field count fails" [B cfgPol] Fails, withRefs [badLenRef])
      , (ProbeCase "malformed CaseConfigV1 non-bytes field fails" [B cfgPol] Fails, withRefs [badFieldRef])
      ]

hubActiveOperatorsCases :: [(ProbeCase, Tx -> Tx)]
hubActiveOperatorsCases =
  let hubPol = h28 0x71
      actPol = h28 0x72
      fpPol = h28 0x73
      fpAddr = addrScriptD (h28 0x74)
      hubDatum = hubOracleDatumD actPol fpPol fpAddr
      decoy = mkIn (h32 0x01) 0 (mkTxOut (scriptCred (h28 0x70)) (Just (I 1)) [(h28 0x70, hubOracleAssetName, 1)])
      good = mkIn (h32 0x02) 0 (mkTxOut (scriptCred hubPol) (Just hubDatum) [(hubPol, hubOracleAssetName, 1)])
      noDat = mkIn (h32 0x03) 0 (mkTxOut (scriptCred hubPol) Nothing [(hubPol, hubOracleAssetName, 1)])
      shortDat = mkIn (h32 0x04) 0 (mkTxOut (scriptCred hubPol) (Just (Constr 0 [B (h28 0x01)])) [(hubPol, hubOracleAssetName, 1)])
      withRefs rs tx = tx {referenceInputs = rs}
   in [ (ProbeCase "cost: reads active_operators policy" [B hubPol] (Returns (B actPol)), withRefs [decoy, good])
      , (ProbeCase "missing hub NFT fails" [B hubPol] Fails, withRefs [decoy])
      , (ProbeCase "NoDatum fails" [B hubPol] Fails, withRefs [noDat])
      , (ProbeCase "too few hub datum fields fails" [B hubPol] Fails, withRefs [shortDat])
      ]

hubFraudProofCases :: [(ProbeCase, Tx -> Tx)]
hubFraudProofCases =
  let hubPol = h28 0x71
      actPol = h28 0x72
      fpPol = h28 0x73
      unstakedAddr = addrScriptD (h28 0x74)
      inlineStakedAddr = Constr 0 [Constr 1 [B (h28 0x74)], Constr 0 [Constr 0 [Constr 0 [B (h28 0x75)]]]]
      pointerStakedAddr = Constr 0 [Constr 0 [B (h28 0x74)], Constr 0 [Constr 1 [I 100, I 2, I 3]]]
      badAddr = Constr 0 [Constr 1 [B (h28 0x74)], I 5]
      decoy = mkIn (h32 0x01) 0 (mkTxOut (scriptCred (h28 0x70)) (Just (I 1)) [(h28 0x70, hubOracleAssetName, 1)])
      mkHub addr = mkIn (h32 0x02) 0 (mkTxOut (scriptCred hubPol) (Just (hubOracleDatumD actPol fpPol addr)) [(hubPol, hubOracleAssetName, 1)])
      withRefs rs tx = tx {referenceInputs = rs}
   in [ (ProbeCase "cost: unstaked script address" [B hubPol] (Returns (Constr 0 [B fpPol, unstakedAddr])), withRefs [decoy, mkHub unstakedAddr])
      , (ProbeCase "inline-staked address" [B hubPol] (Returns (Constr 0 [B fpPol, inlineStakedAddr])), withRefs [mkHub inlineStakedAddr])
      , (ProbeCase "pointer-staked address" [B hubPol] (Returns (Constr 0 [B fpPol, pointerStakedAddr])), withRefs [mkHub pointerStakedAddr])
      , (ProbeCase "malformed Address fails" [B hubPol] Fails, withRefs [mkHub badAddr])
      , (ProbeCase "missing hub NFT fails" [B hubPol] Fails, withRefs [decoy])
      ]

disputeBondSpendCases :: [(ProbeCase, Tx -> Tx)]
disputeBondSpendCases =
  let casePol = h28 0xc0
      bondSh = h28 0xb0
      prover = h28 0xa1
      hdrHash = h28 0xaa
      caseId = h32 0xcd
      otherCaseId = h32 0xce
      shortCaseId = BS.replicate 31 0xcd
      txHash = h32 0x01
      caseRef = TxOutRef (TxId (toBuiltin txHash)) 0
      bondRef = TxOutRef (TxId (toBuiltin txHash)) 1
      bondRef2 = TxOutRef (TxId (toBuiltin txHash)) 2
      caseIn nft = mkIn txHash 0 (mkTxOut (scriptCred casePol) Nothing [(casePol, nft, 1)])
      caseInNoNft = mkIn txHash 0 (mkTxOut (scriptCred casePol) Nothing [])
      bondIn ref mMarker =
        mkIn txHash (txOutRefIdx ref) $
          mkTxOut (scriptCred bondSh) (Just (bondDatumD hdrHash prover caseId)) [(casePol, m, 1) | Just m <- [mMarker]]
      goodDatum = optD (Just (bondDatumD hdrHash prover caseId))
      shortDatum = optD (Just (bondDatumD hdrHash prover shortCaseId))
      closeRed = caseCloseRedeemerD 1 0 1
      threadCloseRed = threadCloseRedeemerD 0 1 winnerChallengerWins (h28 0xe3)
      honestTx tx =
        tx
          { inputs = [caseIn caseId, bondIn bondRef (Just (bondMarkerNameModel caseId))]
          , redeemers = (Spending caseRef, closeRed) : tx.redeemers
          }
   in [ ( ProbeCase "cost: honest bond settle" [B casePol, goodDatum, settleWithCaseD 0, outRefD txHash 1] (Returns (boolD True))
        , honestTx
        )
      , ( ProbeCase "bond without marker -> False" [B casePol, goodDatum, settleWithCaseD 0, outRefD txHash 1] (Returns (boolD False))
        , \tx ->
            tx
              { inputs = [caseIn caseId, bondIn bondRef Nothing]
              , redeemers = (Spending caseRef, closeRed) : tx.redeemers
              }
        )
      , ( ProbeCase "bond with another case's marker -> False" [B casePol, goodDatum, settleWithCaseD 0, outRefD txHash 1] (Returns (boolD False))
        , \tx ->
            tx
              { inputs = [caseIn caseId, bondIn bondRef (Just (bondMarkerNameModel otherCaseId))]
              , redeemers = (Spending caseRef, closeRed) : tx.redeemers
              }
        )
      , ( ProbeCase "case input holds another case NFT -> False" [B casePol, goodDatum, settleWithCaseD 0, outRefD txHash 1] (Returns (boolD False))
        , \tx ->
            tx
              { inputs = [caseIn otherCaseId, bondIn bondRef (Just (bondMarkerNameModel caseId))]
              , redeemers = (Spending caseRef, closeRed) : tx.redeemers
              }
        )
      , ( ProbeCase "case input holds no NFT -> False" [B casePol, goodDatum, settleWithCaseD 0, outRefD txHash 1] (Returns (boolD False))
        , \tx ->
            tx
              { inputs = [caseInNoNft, bondIn bondRef (Just (bondMarkerNameModel caseId))]
              , redeemers = (Spending caseRef, closeRed) : tx.redeemers
              }
        )
      , ( ProbeCase "case close names another bond -> False" [B casePol, goodDatum, settleWithCaseD 0, outRefD txHash 2] (Returns (boolD False))
        , \tx ->
            tx
              { inputs = [caseIn caseId, bondIn bondRef (Just (bondMarkerNameModel caseId)), bondIn bondRef2 (Just (bondMarkerNameModel caseId))]
              , redeemers = (Spending caseRef, closeRed) : tx.redeemers
              }
        )
      , -- Lazy short-circuit: short case_id with earlier conjunct False returns False instead of failing
        ( ProbeCase "lazy short-circuit: short case_id when case NFT mismatches -> False" [B casePol, shortDatum, settleWithCaseD 0, outRefD txHash 1] (Returns (boolD False))
        , honestTx
        )
      , ( ProbeCase "short case_id fails when reaching bond_marker_name" [B casePol, shortDatum, settleWithCaseD 0, outRefD txHash 1] Fails
        , \tx ->
            tx
              { inputs = [caseIn shortCaseId, bondIn bondRef Nothing]
              , redeemers = (Spending caseRef, closeRed) : tx.redeemers
              }
        )
      , ( ProbeCase "None datum fails" [B casePol, optD Nothing, settleWithCaseD 0, outRefD txHash 1] Fails
        , honestTx
        )
      , ( ProbeCase "ThreadClose instead of CaseClose fails" [B casePol, goodDatum, settleWithCaseD 0, outRefD txHash 1] Fails
        , \tx ->
            tx
              { inputs = [caseIn caseId, bondIn bondRef (Just (bondMarkerNameModel caseId))]
              , redeemers = (Spending caseRef, threadCloseRed) : tx.redeemers
              }
        )
      , ( ProbeCase "missing case spend redeemer fails" [B casePol, goodDatum, settleWithCaseD 0, outRefD txHash 1] Fails
        , \tx -> tx {inputs = [caseIn caseId, bondIn bondRef (Just (bondMarkerNameModel caseId))]}
        )
      , ( ProbeCase "negative case_input_index fails" [B casePol, goodDatum, settleWithCaseD (-1), outRefD txHash 1] Fails
        , honestTx
        )
      , ( ProbeCase "out-of-bounds bond_input_index fails" [B casePol, goodDatum, settleWithCaseD 0, outRefD txHash 1] Fails
        , \tx ->
            tx
              { inputs = [caseIn caseId, bondIn bondRef (Just (bondMarkerNameModel caseId))]
              , redeemers = (Spending caseRef, caseCloseRedeemerD 5 0 1) : tx.redeemers
              }
        )
      ]

-- 4. Validation case-thread probes (validation_trace_case_v1) -----------------

threadProbes :: Ledger -> TestTree
threadProbes ledger =
  testGroup
    "validation_case_thread_v1"
    [ probe
        ledger
        "validation_trace_case_v1.reveal_defender_midpoint.mint"
        (plam $ \a -> prevealDefenderMidpoint # pat 0 a # pat 1 a # int 2 a # pat 3 a)
        revealDefenderMidpointCases
    , probe
        ledger
        "validation_trace_case_v1.reveal_challenger_midpoint.mint"
        (plam $ \a -> prevealChallengerMidpoint preprodTesting # pat 0 a # pat 1 a # int 2 a # pat 3 a)
        revealChallengerMidpointCases
    , probe
        ledger
        "validation_trace_case_v1.enter_resolution.mint"
        (plam $ \a -> penterResolution # pat 0 a # int 1 a # pat 2 a)
        enterResolutionCases
    , probe
        ledger
        "validation_trace_case_v1.timeout_winner.mint"
        (plam $ \a -> ptimeoutWinner # pat 0 a # int 1 a)
        timeoutWinnerCases
    , probeWith
        ledger
        "validation_trace_case_v1.closes_into_case.mint"
        ( ofTransaction $ \tx a ->
            boolOut (pclosesIntoCase # str 0 a # int 1 a # int 2 a # pat 3 a # pat 4 a # tx)
        )
        closesIntoCaseCases
    ]

-- | Depth-2 (4-state, step_count=3) defender & challenger bisection fixtures:
-- both agree at 0, agree at 1 (first scenario) or disagree at 1 (second scenario).
bisectionFixture ::
  ( ThreadSpec
  , ByteString
  , Data
  , ByteString
  , Data
  , ByteString
  , Data
  )
bisectionFixture =
  let h0 = h32 0x10
      h1Agree = h32 0x20
      h1ChDisagree = h32 0x29
      h2Def = h32 0x31
      h2Ch = h32 0x39
      h3Def = h32 0x41
      h3Ch = h32 0x49
      defLeaves = [h0, h1Agree, h2Def, h3Def]
      chLeavesAgree = [h0, h1Agree, h2Ch, h3Ch]
      chLeavesDisagree = [h0, h1ChDisagree, h2Ch, h3Ch]
      defRoot = buildTraceRoot defLeaves
      chRootAgree = buildTraceRoot chLeavesAgree
      chRootDisagree = buildTraceRoot chLeavesDisagree
      defPrf1 = buildTraceProof defLeaves 1
      chPrf1Agree = buildTraceProof chLeavesAgree 1
      chPrf1Disagree = buildTraceProof chLeavesDisagree 1
      c3 =
        sampleCase
          { csStepCount = 3
          , csChallengerRoot = chRootAgree
          , csAgreedInitialHash = h0
          , csChallengerTerminalHash = h3Ch
          }
      -- open_thread starts with low=0, high=3, turn = AwaitingOperator { midpoint = 1 }
      t0 = openThreadSpec c3 (h32 0xcd) (h28 0x11) defRoot h3Def (c3.csStartedAt + 10_000) (c3.csStartedAt + 20_000)
   in (t0, h1Agree, defPrf1, h1Agree, chPrf1Agree, chRootDisagree, chPrf1Disagree)

revealDefenderMidpointCases :: [ProbeCase]
revealDefenderMidpointCases =
  let (t0, h1Def, defPrf1, _, _, _, _) = bisectionFixture
      t1 = revealDefenderMidpointModel t0 1 h1Def (t0.tsTurnStartedAt + 5_000) (t0.tsTurnStartedAt + 12_000)
      tExact = revealDefenderMidpointModel t0 1 h1Def (t0.tsTurnStartedAt + t0.tsDefenderClockMs) (t0.tsTurnStartedAt + t0.tsDefenderClockMs + 1_000)
      wrongIdxPrf = traceProofD 2 h1Def [h32 0x01, h32 0x02]
      badRootPrf = traceProofD 1 (h32 0xfe) [h32 0x01, h32 0x02]
   in [ ProbeCase
          "cost: valid defender reveal at midpoint=1"
          [threadD t0, defPrf1, I (t0.tsTurnStartedAt + 5_000), I (t0.tsTurnStartedAt + 12_000)]
          (Returns (threadD t1))
      , ProbeCase
          "exact defender clock exhaustion succeeds"
          [threadD t0, defPrf1, I (t0.tsTurnStartedAt + t0.tsDefenderClockMs), I (t0.tsTurnStartedAt + t0.tsDefenderClockMs + 1_000)]
          (Returns (threadD tExact))
      , ProbeCase
          "defender clock overrun fails"
          [threadD t0, defPrf1, I (t0.tsTurnStartedAt + t0.tsDefenderClockMs + 1), I (t0.tsTurnStartedAt + t0.tsDefenderClockMs + 5_000)]
          Fails
      , ProbeCase
          "wrong turn (AwaitingChallenger) fails"
          [threadD t1, defPrf1, I (t1.tsTurnStartedAt + 1_000), I (t1.tsTurnStartedAt + 2_000)]
          Fails
      , ProbeCase
          "wrong turn (ReadyForOneStep) fails"
          [threadD t0 {tsTurn = Constr turnReadyForOneStep []}, defPrf1, I (t0.tsTurnStartedAt + 1_000), I (t0.tsTurnStartedAt + 2_000)]
          Fails
      , ProbeCase
          "wrong proof state_index fails"
          [threadD t0, wrongIdxPrf, I (t0.tsTurnStartedAt + 1_000), I (t0.tsTurnStartedAt + 2_000)]
          Fails
      , ProbeCase
          "invalid trace proof fails"
          [threadD t0, badRootPrf, I (t0.tsTurnStartedAt + 1_000), I (t0.tsTurnStartedAt + 2_000)]
          Fails
      ]

revealChallengerMidpointCases :: [ProbeCase]
revealChallengerMidpointCases =
  let (t0, h1Def, _, h1ChAgree, chPrf1Agree, chRootDisagree, chPrf1Disagree) = bisectionFixture
      t1Agree = revealDefenderMidpointModel t0 1 h1Def (t0.tsTurnStartedAt + 5_000) (t0.tsTurnStartedAt + 12_000)
      t1Disagree = t1Agree {tsChallengerRoot = chRootDisagree}
      -- Agree at midpoint=1: low moves 0->1, high stays 3 -> next turn AwaitingOperator { midpoint = 2 }
      t2Agree = revealChallengerMidpointModel t1Agree 1 h1Def h1ChAgree (t1Agree.tsTurnStartedAt + 7_000) (t1Agree.tsTurnStartedAt + 15_000)
      -- Disagree at midpoint=1: low stays 0, high moves 3->1 -> next turn ReadyForOneStep!
      t2Disagree = revealChallengerMidpointModel t1Disagree 1 h1Def (h32 0x29) (t1Disagree.tsTurnStartedAt + 7_000) (t1Disagree.tsTurnStartedAt + 15_000)
      -- Max bisection rounds boundary: round = 31 succeeds (32 <= 32), round = 32 fails (33 > 32)
      tRound31 = t1Agree {tsRound = preprodTesting.maxBisectionRounds - 1}
      t2Round32 = revealChallengerMidpointModel tRound31 1 h1Def h1ChAgree (tRound31.tsTurnStartedAt + 1_000) (tRound31.tsTurnStartedAt + 2_000)
      tRound32 = t1Agree {tsRound = preprodTesting.maxBisectionRounds}
      -- Degenerate interval: high_index == midpoint when agreeing -> next_high == next_low -> Fails
      tDegenerate = t1Agree {tsHighIndex = 1}
   in [ ProbeCase
          "cost: midpoint agrees -> low advances, AwaitingOperator(2)"
          [threadD t1Agree, chPrf1Agree, I (t1Agree.tsTurnStartedAt + 7_000), I (t1Agree.tsTurnStartedAt + 15_000)]
          (Returns (threadD t2Agree))
      , ProbeCase
          "cost: midpoint disagrees -> high shrinks to 1, ReadyForOneStep"
          [threadD t1Disagree, chPrf1Disagree, I (t1Disagree.tsTurnStartedAt + 7_000), I (t1Disagree.tsTurnStartedAt + 15_000)]
          (Returns (threadD t2Disagree))
      , ProbeCase
          "round 31 -> 32 (exact max_bisection_rounds) succeeds"
          [threadD tRound31, chPrf1Agree, I (tRound31.tsTurnStartedAt + 1_000), I (tRound31.tsTurnStartedAt + 2_000)]
          (Returns (threadD t2Round32))
      , ProbeCase
          "round 32 -> 33 exceeds max_bisection_rounds and fails"
          [threadD tRound32, chPrf1Agree, I (tRound32.tsTurnStartedAt + 1_000), I (tRound32.tsTurnStartedAt + 2_000)]
          Fails
      , ProbeCase
          "degenerate next_high <= next_low fails"
          [threadD tDegenerate, chPrf1Agree, I (tDegenerate.tsTurnStartedAt + 1_000), I (tDegenerate.tsTurnStartedAt + 2_000)]
          Fails
      , ProbeCase
          "wrong turn (AwaitingOperator) fails"
          [threadD t0, chPrf1Agree, I (t0.tsTurnStartedAt + 1_000), I (t0.tsTurnStartedAt + 2_000)]
          Fails
      , ProbeCase
          "challenger clock overrun fails"
          [threadD t1Agree, chPrf1Agree, I (t1Agree.tsTurnStartedAt + t1Agree.tsChallengerClockMs + 1), I (t1Agree.tsTurnStartedAt + t1Agree.tsChallengerClockMs + 5_000)]
          Fails
      , ProbeCase
          "invalid challenger trace proof fails"
          [threadD t1Agree, chPrf1Disagree, I (t1Agree.tsTurnStartedAt + 1_000), I (t1Agree.tsTurnStartedAt + 2_000)]
          Fails
      ]

enterResolutionCases :: [ProbeCase]
enterResolutionCases =
  let (t0, _, _, _, _, _, _) = bisectionFixture
      tReady = t0 {tsLowIndex = 0, tsHighIndex = 1, tsTurn = Constr turnReadyForOneStep []}
      tAfter = enterResolutionModel tReady (tReady.tsTurnStartedAt + 8_000) (tReady.tsTurnStartedAt + 14_000)
      tExact = enterResolutionModel tReady (tReady.tsTurnStartedAt + tReady.tsChallengerClockMs) (tReady.tsTurnStartedAt + tReady.tsChallengerClockMs + 1_000)
   in [ ProbeCase
          "cost: ReadyForOneStep charges challenger clock"
          [threadD tReady, I (tReady.tsTurnStartedAt + 8_000), I (tReady.tsTurnStartedAt + 14_000)]
          (Returns (threadD tAfter))
      , ProbeCase
          "exact challenger clock exhaustion succeeds"
          [threadD tReady, I (tReady.tsTurnStartedAt + tReady.tsChallengerClockMs), I (tReady.tsTurnStartedAt + tReady.tsChallengerClockMs + 1_000)]
          (Returns (threadD tExact))
      , ProbeCase
          "challenger clock overrun fails"
          [threadD tReady, I (tReady.tsTurnStartedAt + tReady.tsChallengerClockMs + 1), I (tReady.tsTurnStartedAt + tReady.tsChallengerClockMs + 5_000)]
          Fails
      , ProbeCase
          "AwaitingOperator turn fails"
          [threadD t0, I (t0.tsTurnStartedAt + 1_000), I (t0.tsTurnStartedAt + 2_000)]
          Fails
      , ProbeCase
          "AwaitingChallenger turn fails"
          [threadD t0 {tsTurn = Constr turnAwaitingChallenger [I 1, B (h32 0x20)]}, I (t0.tsTurnStartedAt + 1_000), I (t0.tsTurnStartedAt + 2_000)]
          Fails
      ]

timeoutWinnerCases :: [ProbeCase]
timeoutWinnerCases =
  let (t0, _, _, _, _, _, _) = bisectionFixture
      tOp = t0 {tsTurnStartedAt = 100, tsDefenderClockMs = 500, tsChallengerClockMs = 800, tsTurn = Constr turnAwaitingOperator [I 1]}
      tCh = tOp {tsTurn = Constr turnAwaitingChallenger [I 1, B (h32 0x20)]}
      tReady = tOp {tsTurn = Constr turnReadyForOneStep []}
   in [ ProbeCase "cost: AwaitingOperator timed out -> ChallengerWins" [threadD tOp, I 601] (Returns (timeoutWinnerModel tOp))
      , ProbeCase "AwaitingOperator at exact deadline fails" [threadD tOp, I 600] Fails
      , ProbeCase "cost: AwaitingChallenger timed out -> DefenderWins" [threadD tCh, I 901] (Returns (timeoutWinnerModel tCh))
      , ProbeCase "AwaitingChallenger at exact deadline fails" [threadD tCh, I 900] Fails
      , ProbeCase "cost: ReadyForOneStep timed out -> DefenderWins" [threadD tReady, I 901] (Returns (timeoutWinnerModel tReady))
      , ProbeCase "ReadyForOneStep at exact deadline fails" [threadD tReady, I 900] Fails
      ]

closesIntoCaseCases :: [(ProbeCase, Tx -> Tx)]
closesIntoCaseCases =
  let pol = h28 0xc0
      otherPol = h28 0xc9
      gameSh = h28 0xd0
      tokName = threadTokenNameModel (h32 0xcd) (h28 0x11)
      otherTok = threadTokenNameModel (h32 0xce) (h28 0x22)
      txHash = h32 0x05
      caseRef = TxOutRef (TxId (toBuiltin txHash)) 0
      caseIn cred = mkIn txHash 0 (mkTxOut cred Nothing [(pol, h32 0xcd, 1)])
      threadIn toks = mkIn txHash 1 (mkTxOut (scriptCred gameSh) Nothing toks)
      validTx outcomeTag tx =
        tx
          { inputs = [caseIn (scriptCred pol), threadIn [(pol, tokName, 1)]]
          , mint = (CurrencySymbol (toBuiltin pol), TokenName (toBuiltin tokName), -1) : tx.mint
          , redeemers = (Spending caseRef, threadCloseRedeemerD 0 1 outcomeTag (h28 0x11)) : tx.redeemers
          }
   in [ ( ProbeCase "cost: closes with DefenderWins" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerDefenderWins []] (Returns (boolD True))
        , validTx winnerDefenderWins
        )
      , ( ProbeCase "cost: closes with ChallengerWins" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerChallengerWins []] (Returns (boolD True))
        , validTx winnerChallengerWins
        )
      , ( ProbeCase "closes with NeitherClaimValid" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerNeitherClaimValid []] (Returns (boolD True))
        , validTx winnerNeitherClaimValid
        )
      , ( ProbeCase "case at wrong script hash -> False" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerChallengerWins []] (Returns (boolD False))
        , \tx ->
            tx
              { inputs = [caseIn (scriptCred otherPol), threadIn [(pol, tokName, 1)]]
              , mint = (CurrencySymbol (toBuiltin pol), TokenName (toBuiltin tokName), -1) : tx.mint
              , redeemers = (Spending caseRef, threadCloseRedeemerD 0 1 winnerChallengerWins (h28 0x11)) : tx.redeemers
              }
        )
      , ( ProbeCase "case at PubKey address -> False" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerChallengerWins []] (Returns (boolD False))
        , \tx ->
            tx
              { inputs = [caseIn (pkhCred (h28 0x55)), threadIn [(pol, tokName, 1)]]
              , mint = (CurrencySymbol (toBuiltin pol), TokenName (toBuiltin tokName), -1) : tx.mint
              , redeemers = (Spending caseRef, threadCloseRedeemerD 0 1 winnerChallengerWins (h28 0x11)) : tx.redeemers
              }
        )
      , ( ProbeCase "outcome mismatch -> False" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerDefenderWins []] (Returns (boolD False))
        , validTx winnerChallengerWins
        )
      , ( ProbeCase "thread token not burned -> False" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerChallengerWins []] (Returns (boolD False))
        , \tx ->
            tx
              { inputs = [caseIn (scriptCred pol), threadIn [(pol, tokName, 1)]]
              , redeemers = (Spending caseRef, threadCloseRedeemerD 0 1 winnerChallengerWins (h28 0x11)) : tx.redeemers
              }
        )
      , ( ProbeCase "wrong thread token burned -> False" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerChallengerWins []] (Returns (boolD False))
        , \tx ->
            tx
              { inputs = [caseIn (scriptCred pol), threadIn [(pol, tokName, 1)]]
              , mint = (CurrencySymbol (toBuiltin pol), TokenName (toBuiltin otherTok), -1) : tx.mint
              , redeemers = (Spending caseRef, threadCloseRedeemerD 0 1 winnerChallengerWins (h28 0x11)) : tx.redeemers
              }
        )
      , ( ProbeCase "own_out_ref mismatch fails" [B pol, I 1, I 0, outRefD txHash 9, Constr winnerChallengerWins []] Fails
        , validTx winnerChallengerWins
        )
      , ( ProbeCase "negative input_index fails" [B pol, I (-1), I 0, outRefD txHash 1, Constr winnerChallengerWins []] Fails
        , validTx winnerChallengerWins
        )
      , ( ProbeCase "thread input missing token fails" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerChallengerWins []] Fails
        , \tx ->
            tx
              { inputs = [caseIn (scriptCred pol), threadIn []]
              , mint = (CurrencySymbol (toBuiltin pol), TokenName (toBuiltin tokName), -1) : tx.mint
              , redeemers = (Spending caseRef, threadCloseRedeemerD 0 1 winnerChallengerWins (h28 0x11)) : tx.redeemers
              }
        )
      , ( ProbeCase "thread input holds qty 2 fails" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerChallengerWins []] Fails
        , \tx ->
            tx
              { inputs = [caseIn (scriptCred pol), threadIn [(pol, tokName, 2)]]
              , mint = (CurrencySymbol (toBuiltin pol), TokenName (toBuiltin tokName), -1) : tx.mint
              , redeemers = (Spending caseRef, threadCloseRedeemerD 0 1 winnerChallengerWins (h28 0x11)) : tx.redeemers
              }
        )
      , ( ProbeCase "thread input holds two distinct tokens under policy fails" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerChallengerWins []] Fails
        , \tx ->
            tx
              { inputs = [caseIn (scriptCred pol), threadIn [(pol, tokName, 1), (pol, otherTok, 1)]]
              , mint = (CurrencySymbol (toBuiltin pol), TokenName (toBuiltin tokName), -1) : tx.mint
              , redeemers = (Spending caseRef, threadCloseRedeemerD 0 1 winnerChallengerWins (h28 0x11)) : tx.redeemers
              }
        )
      , ( ProbeCase "case spent with CaseClose instead of ThreadClose fails" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerChallengerWins []] Fails
        , \tx ->
            tx
              { inputs = [caseIn (scriptCred pol), threadIn [(pol, tokName, 1)]]
              , mint = (CurrencySymbol (toBuiltin pol), TokenName (toBuiltin tokName), -1) : tx.mint
              , redeemers = (Spending caseRef, caseCloseRedeemerD 1 0 1) : tx.redeemers
              }
        )
      , ( ProbeCase "missing case spend redeemer fails" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerChallengerWins []] Fails
        , \tx ->
            tx
              { inputs = [caseIn (scriptCred pol), threadIn [(pol, tokName, 1)]]
              , mint = (CurrencySymbol (toBuiltin pol), TokenName (toBuiltin tokName), -1) : tx.mint
              }
        )
      , ( ProbeCase "out-of-bounds case_input_index fails" [B pol, I 1, I 5, outRefD txHash 1, Constr winnerChallengerWins []] Fails
        , validTx winnerChallengerWins
        )
      , ( ProbeCase "malformed ThreadClose outcome tag fails" [B pol, I 1, I 0, outRefD txHash 1, Constr winnerChallengerWins []] Fails
        , \tx ->
            tx
              { inputs = [caseIn (scriptCred pol), threadIn [(pol, tokName, 1)]]
              , mint = (CurrencySymbol (toBuiltin pol), TokenName (toBuiltin tokName), -1) : tx.mint
              , redeemers = (Spending caseRef, Constr 2 [I 0, I 1, Constr 9 [], B (h28 0x11)]) : tx.redeemers
              }
        )
      ]
