{-# LANGUAGE OverloadedStrings #-}

{- | Kernel probe test suite for @K089-vm-witness@ (Part 1 of 2 of
@onchain/aiken/lib/midgard/validation-machine/witness.ak@):

* "Midgard.FaultProof.ValidationMachine.WitnessPhaseA" (sections 1-5: input
  sets, signatures, phase-A native scripts, phase-A script preconditions,
  resolution schedule & initial resolve-inputs witness) against
  @vm_witness_phase_a_v1.ak@ (19 probes);
* "Midgard.FaultProof.ValidationMachine.WitnessPostResolve" (sections 6-8:
  native scripts handoff, value & mint codecs, CEK witness control) against
  @vm_witness_post_v1.ak@ (11 probes).
-}
module Kernels.VmWitness1 (tests) where

import Data.ByteString qualified as BS
import Kernels.NativeTxSupport (
  boolD,
  bs,
  pbool,
  pbytes,
  pbytesD,
  pint,
 )
import Kernels.VmWitness1Model
import Midgard.FaultProof.ValidationMachine.WitnessCore (pnativeScriptsControlFromData)
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (
  emptyResolutionScheduleHash,
  pencodeInputSetsScanWitness,
  pencodePhaseANativeScriptsScanWitness,
  pencodePhaseAScriptPreconditionsWitness,
  pencodeResolveInputsInitialWitness,
  pencodeSignaturesScanWitness,
  pinputSetsControlFromData,
  pinputSetsControlFromWitness,
  pinputSetsControlIsBound,
  pinputSetsControlToData,
  pphaseANativeControlFromData,
  pphaseANativeControlFromWitness,
  pphaseANativeControlIsBound,
  pphaseANativeControlIsBoundCarried,
  pphaseANativeControlToData,
  pphaseANativePayloadControlIsBound,
  pphaseAScriptPreconditionsControlFromData,
  pphaseAScriptPreconditionsControlFromWitness,
  pphaseAScriptPreconditionsControlIsBound,
  pphaseAScriptPreconditionsControlToData,
  presetPhaseANativeControlData,
  presolutionScheduleNodeHash,
  psignaturesControlFromData,
  psignaturesControlFromWitness,
  psignaturesControlIsBound,
  psignaturesControlToData,
  ptransactionResolutionScheduleHash,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPostResolve (
  pcekControlDataIsContextStepV1,
  pcekControlDataIsCoreStepV1,
  pcekControlDataIsExecutionSelectionV1,
  pcekControlDataIsFinishV1,
  pcekWitnessControlFromData,
  pcekWitnessControlToData,
  pcekWitnessControlV1,
  pcekWitnessIsWellFormedV1,
  pencodeNativeScriptsWitnessV1,
  pencodeValueAccumulatorData,
  pencodeValueAndMintControlV1,
  pencodeValueAndMintWitnessV1,
  pinitialValueAccumulatorData,
  pvalueAndMintControlFromData,
  pvalueAndMintControlFromWitness,
  pvalueAndMintControlToData,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  pconstrTag,
  phaseCek,
  phaseInputSets,
  phasePhaseANativeScripts,
  phasePhaseAScriptPreconditions,
  phaseSignatures,
  sourceKindForced,
  sourceKindNormal,
  verdictPending,
 )
import Midgard.Lib.Data (pat, pconstrFields)
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  NativeTxWitnessSetCompact (..),
  TxCompactView (..),
 )
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (..))
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), probe)

-- Probe Data adapters ---------------------------------------------------------

pboolArg :: Integer -> Term s (PBuiltinList PData) -> Term s PBool
pboolArg i args = pconstrTag (pat i args) #== 1

pverifiedViewFromData :: Term s PData -> TxCompactView s
pverifiedViewFromData verifiedD =
  let tc = pconstrFields (pat 2 (pconstrFields verifiedD))
      b = pconstrFields (pat 0 tc)
   in TxCompactView
        { body =
            NativeTxBodyCompact
              { spendInputsHash = pbytes 0 b
              , referenceInputsHash = pbytes 1 b
              , outputsHash = pbytes 2 b
              , fee = pint 3 b
              , validityIntervalStart = pint 4 b
              , validityIntervalEnd = pint 5 b
              , requiredObserversHash = pbytes 6 b
              , requiredSignersHash = pbytes 7 b
              , mintHash = pbytes 8 b
              , scriptIntegrityHash = pbytes 9 b
              , auxiliaryDataHash = pbytes 10 b
              , networkId = pint 11 b
              }
        , witnessSetHash = pbytes 1 tc
        , validityCode = pcon PNothing
        }

pwsCompactFromData :: Term s PData -> NativeTxWitnessSetCompact s
pwsCompactFromData d =
  let fs = pconstrFields d
   in NativeTxWitnessSetCompact
        { addrTxWitsHash = pbytes 0 fs
        , scriptTxWitsHash = pbytes 1 fs
        , redeemerTxWitsHash = pbytes 2 fs
        }

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "K089 validation-machine witness Part 1 (Phase-A, schedule, native handoff, value/mint, CEK)"
    [ inputSetsTests ledger
    , signaturesTests ledger
    , phaseANativeTests ledger
    , preconditionsTests ledger
    , scheduleAndResolveTests ledger
    , postResolveTests ledger
    ]

-- Shared fixture builder ------------------------------------------------------

mkBaseState :: TxFixture -> Integer -> Integer -> BS.ByteString -> Data
mkBaseState fx phase pc w =
  stateD
    StateSpec
      { stTxId = fx.fxTxId
      , stTxComm = fx.fxTxComm
      , stCtxHash = hashValidationContext defaultCtxCbor
      , stSourceKind = fx.fxSourceKind
      , stPriorRoot = h32 0xaa
      , stPhase = phase
      , stPc = pc
      , stWorkRoot = hashWorkWitness phase pc w
      , stVerdict = verdictPending
      , stRejHash = noRejectionCodeHash
      }

-- 1. Input sets (3 probes) ----------------------------------------------------

inputSetsTests :: Ledger -> TestTree
inputSetsTests ledger =
  let fxNonEmpty = mkTxFixture sourceKindNormal [(0, field [encodeMidgardTxInputModel (h32 0x01) 0, encodeMidgardTxInputModel (h32 0x02) 5]), (1, field [encodeMidgardTxInputModel (h32 0x03) 1])]
      fxEmpty = mkTxFixture sourceKindForced []
      c = mkInputSetsSpec fxNonEmpty
      cEmpty =
        c
          { isCompact = fxEmpty.fxCompactCbor
          , isWs = fxEmpty.fxWitnessSetCbor
          , isLengths = fxEmpty.fxLengthsCbor
          , isSpendCnt = 0
          , isRefCnt = 0
          , isSpendSeen = 0
          , isRefSeen = 0
          , isLastKey = ""
          , isLastField = -1
          , isLastItem = -1
          , isResSched = emptySchedHashModel
          }
      cSentinel = c {isSpendCnt = -1, isRefCnt = -1, isSpendSeen = 0, isRefSeen = 0, isResSched = emptySchedHashModel}
      w = encodeInputSetsModel c
      wEmpty = encodeInputSetsModel cEmpty
      wSentinel = encodeInputSetsModel cSentinel
      pre = mkBaseState fxNonEmpty phaseInputSets 1 w
      preEmpty = mkBaseState fxEmpty phaseInputSets 1 wEmpty
      preSentinel = mkBaseState fxNonEmpty phaseInputSets 1 wSentinel
      vv = verifiedViewD fxNonEmpty
      vvEmpty = verifiedViewD fxEmpty
      encodeArgs x =
        [ B x.isCompact
        , B x.isWs
        , B x.isLengths
        , B x.isCtx
        , I x.isSpendCnt
        , I x.isRefCnt
        , I x.isSpendSeen
        , I x.isRefSeen
        , B x.isLastKey
        , I x.isLastField
        , I x.isLastItem
        , B x.isCachedHead
        , B x.isResSched
        ]
   in testGroup
        "witness (1. input sets)"
        [ probe
            ledger
            "vm_witness_phase_a_v1.encode_input_sets_scan_witness.mint"
            ( plam $ \args ->
                pbytesD
                  ( pencodeInputSetsScanWitness
                      (pbytes 0 args)
                      (pbytes 1 args)
                      (pbytes 2 args)
                      (pbytes 3 args)
                      (pint 4 args)
                      (pint 5 args)
                      (pint 6 args)
                      (pint 7 args)
                      (pbytes 8 args)
                      (pint 9 args)
                      (pint 10 args)
                      (pbytes 11 args)
                      (pbytes 12 args)
                  )
            )
            [ ProbeCase "normal scan witness" (encodeArgs c) (Returns (B w))
            , ProbeCase "sentinel (-1, -1) witness" (encodeArgs cSentinel) (Returns (B wSentinel))
            , ProbeCase "spend_count -2 -> Fails" (encodeArgs c {isSpendCnt = -2}) Fails
            , ProbeCase "ref_count -2 -> Fails" (encodeArgs c {isRefCnt = -2}) Fails
            , ProbeCase "spend_seen -1 -> Fails" (encodeArgs c {isSpendSeen = -1}) Fails
            , ProbeCase "ref_seen -1 -> Fails" (encodeArgs c {isRefSeen = -1}) Fails
            , ProbeCase "short 31B schedule hash -> Fails" (encodeArgs c {isResSched = bs 31 0x77}) Fails
            , ProbeCase "cost: normal scan witness" (encodeArgs c) (Returns (B w))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.input_sets_control_from_witness.mint"
            (plam $ \args -> pinputSetsControlFromWitness (pbytes 0 args) pinputSetsControlToData)
            [ ProbeCase "roundtrip normal" [B w] (Returns (inputSetsD c))
            , ProbeCase "roundtrip empty" [B wEmpty] (Returns (inputSetsD cEmpty))
            , ProbeCase "12-element witness -> Fails" [B ("\x8c" <> BS.drop 1 (BS.take (BS.length w - 34) w))] Fails
            , ProbeCase "invalid CBOR -> Fails" [B "\xff"] Fails
            , ProbeCase "cost: normal control" [B w] (Returns (inputSetsD c))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.input_sets_control_is_bound.mint"
            ( plam $ \args ->
                pinputSetsControlFromData (pat 2 args) $ \ctrl ->
                  pbool (pinputSetsControlIsBound (pat 0 args) (pat 1 args) ctrl (pverifiedViewFromData (pat 3 args)))
            )
            [ ProbeCase "non-empty bound -> True" [pre, transitionD w pre, inputSetsD c, vv] (Returns (boolD True))
            , ProbeCase "empty forced bound -> True" [preEmpty, transitionD wEmpty preEmpty, inputSetsD cEmpty, vvEmpty] (Returns (boolD True))
            , ProbeCase "sentinel (-1, -1) bound -> True" [preSentinel, transitionD wSentinel preSentinel, inputSetsD cSentinel, vv] (Returns (boolD True))
            , ProbeCase "seen==0 with non-empty schedule -> False" [preSentinel, transitionD wSentinel preSentinel, inputSetsD cSentinel {isResSched = h32 0x99}, vv] (Returns (boolD False))
            , ProbeCase "spend_count 16385 > max -> False" [pre, transitionD w pre, inputSetsD c {isSpendCnt = 16_385}, vv] (Returns (boolD False))
            , ProbeCase "spend_seen > spend_count -> False" [pre, transitionD w pre, inputSetsD c {isSpendSeen = 3}, vv] (Returns (boolD False))
            , ProbeCase "non-canonical indefinite witness -> False" [pre, transitionD ("\x9f" <> BS.drop 1 w <> "\xff") pre, inputSetsD c, vv] (Returns (boolD False))
            , ProbeCase "short 31B schedule hash with seen > 0 -> Fails in encoder" [pre, transitionD w pre, inputSetsD c {isResSched = bs 31 0x77}, vv] Fails
            , ProbeCase "spend_seen -1 with ref_seen > ref_count -> False (short-circuits)" [pre, transitionD w pre, inputSetsD c {isSpendSeen = -1, isRefSeen = 2}, vv] (Returns (boolD False))
            , ProbeCase "spend_seen -1 with valid ref_seen -> Fails in encoder" [pre, transitionD w pre, inputSetsD c {isSpendSeen = -1, isRefCnt = 2, isRefSeen = 2}, vv] Fails
            , ProbeCase "cost: non-empty bound" [pre, transitionD w pre, inputSetsD c, vv] (Returns (boolD True))
            ]
        ]

-- 2. Signatures (3 probes) ----------------------------------------------------

signaturesTests :: Ledger -> TestTree
signaturesTests ledger =
  let fx = mkTxFixture sourceKindNormal [(4, field [h28 0x21]), (7, field [bs 101 0x71, bs 101 0x72])]
      fxEmpty = mkTxFixture sourceKindNormal []
      c0 = mkSignaturesSpec fx
      c1 = c0 {sgStage = 1, sgAddrSeen = 2, sgPrevSigner = ""}
      c2 = c1 {sgStage = 2, sgReqSeen = 1}
      cEmpty =
        c0
          { sgCompact = fxEmpty.fxCompactCbor
          , sgWs = fxEmpty.fxWitnessSetCbor
          , sgLengths = fxEmpty.fxLengthsCbor
          , sgAddrCnt = 0
          , sgReqCnt = 0
          , sgAddrSeen = 0
          , sgReqSeen = 0
          , sgPrevSigner = ""
          , sgSignerCnt = 0
          , sgSignerPeaks = []
          }
      w0 = encodeSignaturesModel c0
      w1 = encodeSignaturesModel c1
      w2 = encodeSignaturesModel c2
      wEmpty = encodeSignaturesModel cEmpty
      pre0 = mkBaseState fx phaseSignatures 2 w0
      pre1 = mkBaseState fx phaseSignatures 3 w1
      pre2 = mkBaseState fx phaseSignatures 4 w2
      preEmpty = mkBaseState fxEmpty phaseSignatures 2 wEmpty
      vv = verifiedViewD fx
      ws = wsCompactD fx
      vvEmpty = verifiedViewD fxEmpty
      wsEmpty = wsCompactD fxEmpty
      encodeArgs x =
        [ B x.sgCompact
        , B x.sgWs
        , B x.sgLengths
        , B x.sgCtx
        , B x.sgResSched
        , I x.sgStage
        , I x.sgAddrCnt
        , I x.sgReqCnt
        , I x.sgAddrSeen
        , I x.sgReqSeen
        , B x.sgPrevSigner
        , I x.sgSignerCnt
        , peaksD x.sgSignerPeaks
        , I x.sgFirstInv
        ]
   in testGroup
        "witness (2. signatures)"
        [ probe
            ledger
            "vm_witness_phase_a_v1.encode_signatures_scan_witness.mint"
            ( plam $ \args ->
                pbytesD
                  ( pencodeSignaturesScanWitness
                      (pbytes 0 args)
                      (pbytes 1 args)
                      (pbytes 2 args)
                      (pbytes 3 args)
                      (pbytes 4 args)
                      (pint 5 args)
                      (pint 6 args)
                      (pint 7 args)
                      (pint 8 args)
                      (pint 9 args)
                      (pbytes 10 args)
                      (pint 11 args)
                      (pasList # pat 12 args)
                      (pint 13 args)
                  )
            )
            [ ProbeCase "stage 0 scan witness" (encodeArgs c0) (Returns (B w0))
            , ProbeCase "stage 2 witness" (encodeArgs c2) (Returns (B w2))
            , ProbeCase "stage 3 -> Fails" (encodeArgs c0 {sgStage = 3}) Fails
            , ProbeCase "short 27B prev_signer -> Fails" (encodeArgs c0 {sgPrevSigner = bs 27 0x21}) Fails
            , ProbeCase "malformed signer peaks -> Fails" (encodeArgs c0 {sgSignerPeaks = []}) Fails
            , ProbeCase "first_invalid -2 -> Fails" (encodeArgs c0 {sgFirstInv = -2}) Fails
            , ProbeCase "cost: stage 0 scan witness" (encodeArgs c0) (Returns (B w0))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.signatures_control_from_witness.mint"
            (plam $ \args -> psignaturesControlFromWitness (pbytes 0 args) psignaturesControlToData)
            [ ProbeCase "roundtrip stage 0" [B w0] (Returns (signaturesD c0))
            , ProbeCase "roundtrip empty" [B wEmpty] (Returns (signaturesD cEmpty))
            , ProbeCase "invalid CBOR -> Fails" [B "\xff"] Fails
            , ProbeCase "cost: stage 0 control" [B w0] (Returns (signaturesD c0))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.signatures_control_is_bound.mint"
            ( plam $ \args ->
                psignaturesControlFromData (pat 2 args) $ \ctrl ->
                  pbool
                    ( psignaturesControlIsBound
                        (pat 0 args)
                        (pat 1 args)
                        ctrl
                        (pverifiedViewFromData (pat 3 args))
                        (pwsCompactFromData (pat 4 args))
                    )
            )
            [ ProbeCase "stage 0 bound -> True" [pre0, transitionD w0 pre0, signaturesD c0, vv, ws] (Returns (boolD True))
            , ProbeCase "stage 1 bound -> True" [pre1, transitionD w1 pre1, signaturesD c1, vv, ws] (Returns (boolD True))
            , ProbeCase "stage 2 bound -> True" [pre2, transitionD w2 pre2, signaturesD c2, vv, ws] (Returns (boolD True))
            , ProbeCase "empty fields bound -> True" [preEmpty, transitionD wEmpty preEmpty, signaturesD cEmpty, vvEmpty, wsEmpty] (Returns (boolD True))
            , ProbeCase "stage 2 incomplete required -> False" [pre2, transitionD w2 pre2, signaturesD c2 {sgReqSeen = 0}, vv, ws] (Returns (boolD False))
            , ProbeCase "stage 0 address_seen==0 with first_invalid>=0 -> False" [preEmpty, transitionD wEmpty preEmpty, signaturesD cEmpty {sgFirstInv = 0}, vvEmpty, wsEmpty] (Returns (boolD False))
            , ProbeCase "signer_count > address_seen -> False" [pre0, transitionD w0 pre0, signaturesD c0 {sgSignerCnt = 2, sgSignerPeaks = buildPeaks [h32 0xa1, h32 0xa2]}, vv, ws] (Returns (boolD False))
            , ProbeCase "non-canonical witness -> False" [pre0, transitionD ("\x9f" <> BS.drop 1 w0 <> "\xff") pre0, signaturesD c0, vv, ws] (Returns (boolD False))
            , ProbeCase "cost: stage 0 bound" [pre0, transitionD w0 pre0, signaturesD c0, vv, ws] (Returns (boolD True))
            ]
        ]

-- 3. Phase-A native scripts (6 probes) ----------------------------------------

phaseANativeTests :: Ledger -> TestTree
phaseANativeTests ledger =
  let fx = mkTxFixture sourceKindNormal [(6, field [bs 20 0x61, bs 25 0x62])]
      ws = wsCompactD fx
      c1 = mkPhaseANativeSpec fx
      c0 =
        c1
          { pnStage = 0
          , pnItemLen = 0
          , pnItemComm = ""
          , pnCursor = 0
          , pnStackRoot = ""
          , pnStackDepth = 0
          , pnNodeCnt = 0
          , pnResult = -1
          }
      c2 = c1 {pnStage = 2, pnResult = 1}

      natCtrl = (mkDefaultNativeControl fx) {ncExecutionCursor = 1}
      natCtrlCbor = encodeNativeControlModel natCtrl
      cLateOk =
        c1
          { pnContCbor = natCtrlCbor
          , pnResSched = blake2b256 natCtrlCbor
          , pnScriptCnt = 1
          , pnScriptSeen = 0
          , pnContainsNonNat = 0
          , pnPurpKind = 0
          , pnPurpIdx = 0
          }
      w0 = encodePhaseANativeModel c0
      w1 = encodePhaseANativeModel c1
      w2 = encodePhaseANativeModel c2
      wLate = encodePhaseANativeModel cLateOk

      pre0 = mkBaseState fx phasePhaseANativeScripts 5 w0
      pre1 = mkBaseState fx phasePhaseANativeScripts 6 w1
      pre2 = mkBaseState fx phasePhaseANativeScripts 7 w2
      preLate = mkBaseState fx phasePhaseANativeScripts 8 wLate

      cResetExpected =
        c1
          { pnStage = 0
          , pnScriptCnt = 5
          , pnScriptSeen = 2
          , pnContainsNonNat = 1
          , pnItemLen = 0
          , pnItemComm = ""
          , pnCursor = 0
          , pnStackRoot = ""
          , pnStackDepth = 0
          , pnNodeCnt = 0
          , pnResult = -1
          }

      encodeArgs x =
        [ B x.pnCompact
        , B x.pnWs
        , B x.pnLengths
        , B x.pnCtx
        , B x.pnResSched
        , I x.pnStage
        , I x.pnScriptCnt
        , I x.pnScriptSeen
        , I x.pnContainsNonNat
        , I x.pnItemLen
        , B x.pnItemComm
        , I x.pnCursor
        , B x.pnStackRoot
        , I x.pnStackDepth
        , I x.pnNodeCnt
        , I x.pnResult
        , I x.pnSignerCnt
        , peaksD x.pnSignerPeaks
        , B x.pnContCbor
        , I x.pnPurpKind
        , I x.pnPurpIdx
        ]
   in testGroup
        "witness (3. phase-A native scripts)"
        [ probe
            ledger
            "vm_witness_phase_a_v1.encode_phase_a_native_scripts_scan_witness.mint"
            ( plam $ \args ->
                pbytesD
                  ( pencodePhaseANativeScriptsScanWitness
                      (pbytes 0 args)
                      (pbytes 1 args)
                      (pbytes 2 args)
                      (pbytes 3 args)
                      (pbytes 4 args)
                      (pint 5 args)
                      (pint 6 args)
                      (pint 7 args)
                      (pint 8 args)
                      (pint 9 args)
                      (pbytes 10 args)
                      (pint 11 args)
                      (pbytes 12 args)
                      (pint 13 args)
                      (pint 14 args)
                      (pint 15 args)
                      (pint 16 args)
                      (pasList # pat 17 args)
                      (pbytes 18 args)
                      (pint 19 args)
                      (pint 20 args)
                  )
            )
            [ ProbeCase "normal scan (>64B chunked compact + ctx)" (encodeArgs c1) (Returns (B w1))
            , ProbeCase "late continuation (>64B chunked continuation_cbor)" (encodeArgs cLateOk) (Returns (B wLate))
            , ProbeCase "stage 9 -> Fails" (encodeArgs c1 {pnStage = 9}) Fails
            , ProbeCase "contains_non_native 2 -> Fails" (encodeArgs c1 {pnContainsNonNat = 2}) Fails
            , ProbeCase "short 31B item_commitment -> Fails" (encodeArgs c1 {pnItemComm = bs 31 0x55}) Fails
            , ProbeCase "short 31B stack_root -> Fails" (encodeArgs c1 {pnStackRoot = bs 31 0x66}) Fails
            , ProbeCase "result 2 -> Fails" (encodeArgs c1 {pnResult = 2}) Fails
            , ProbeCase "cost: late continuation" (encodeArgs cLateOk) (Returns (B wLate))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.phase_a_native_control_from_witness.mint"
            (plam $ \args -> pphaseANativeControlFromWitness (pbytes 0 args) pphaseANativeControlToData)
            [ ProbeCase "roundtrip normal" [B w1] (Returns (phaseANativeD c1))
            , ProbeCase "roundtrip late continuation" [B wLate] (Returns (phaseANativeD cLateOk))
            , ProbeCase "invalid CBOR -> Fails" [B "\xff"] Fails
            , ProbeCase "cost: late continuation" [B wLate] (Returns (phaseANativeD cLateOk))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.phase_a_native_control_is_bound.mint"
            ( plam $ \args ->
                pphaseANativeControlFromData (pat 2 args) $ \ctrl ->
                  pbool (pphaseANativeControlIsBound (pat 0 args) (pat 1 args) ctrl (pwsCompactFromData (pat 3 args)))
            )
            [ ProbeCase "stage 0 bound -> True" [pre0, transitionD w0 pre0, phaseANativeD c0, ws] (Returns (boolD True))
            , ProbeCase "stage 1 bound -> True" [pre1, transitionD w1 pre1, phaseANativeD c1, ws] (Returns (boolD True))
            , ProbeCase "stage 2 with result=1 bound -> True" [pre2, transitionD w2 pre2, phaseANativeD c2, ws] (Returns (boolD True))
            , ProbeCase "late continuation valid -> True" [preLate, transitionD wLate preLate, phaseANativeD cLateOk, ws] (Returns (boolD True))
            , ProbeCase "late continuation bad schedule hash -> False" [preLate, transitionD (encodePhaseANativeModel cLateOk {pnResSched = h32 0xee}) preLate, phaseANativeD cLateOk {pnResSched = h32 0xee}, ws] (Returns (boolD False))
            , ProbeCase "late continuation execution_cursor == count -> False" [preLate, transitionD (encodePhaseANativeModel cLateOk {pnContCbor = encodeNativeControlModel natCtrl {ncExecutionCursor = 2}, pnResSched = blake2b256 (encodeNativeControlModel natCtrl {ncExecutionCursor = 2})}) preLate, phaseANativeD cLateOk {pnContCbor = encodeNativeControlModel natCtrl {ncExecutionCursor = 2}, pnResSched = blake2b256 (encodeNativeControlModel natCtrl {ncExecutionCursor = 2})}, ws] (Returns (boolD False))
            , ProbeCase "late continuation invalid CBOR -> Fails" [preLate, transitionD wLate preLate, phaseANativeD cLateOk {pnContCbor = "\xff"}, ws] Fails
            , ProbeCase "stage 2 with result=-1 -> False" [pre2, transitionD w2 pre2, phaseANativeD c2 {pnResult = -1}, ws] (Returns (boolD False))
            , ProbeCase "non-empty stack_root with depth 0 -> False" [pre1, transitionD w1 pre1, phaseANativeD c1 {pnStackDepth = 0}, ws] (Returns (boolD False))
            , ProbeCase "cost: late continuation bound" [preLate, transitionD wLate preLate, phaseANativeD cLateOk, ws] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.phase_a_native_control_is_bound_carried.mint"
            ( plam $ \args ->
                pphaseANativeControlFromData (pat 2 args) $ \ctrl ->
                  pbool (pphaseANativeControlIsBoundCarried (pat 0 args) (pat 1 args) ctrl (pwsCompactFromData (pat 3 args)))
            )
            [ ProbeCase "stage 1 bound -> True" [pre1, transitionD w1 pre1, phaseANativeD c1, ws] (Returns (boolD True))
            , ProbeCase "late continuation carried (skips inner decode) -> True" [preLate, transitionD wLate preLate, phaseANativeD cLateOk, ws] (Returns (boolD True))
            , ProbeCase "late continuation with opaque bytes carried -> True" [mkBaseState fx phasePhaseANativeScripts 8 (encodePhaseANativeModel cLateOk {pnContCbor = "opaque"}), transitionD (encodePhaseANativeModel cLateOk {pnContCbor = "opaque"}) preLate, phaseANativeD cLateOk {pnContCbor = "opaque"}, ws] (Returns (boolD True))
            , ProbeCase "late continuation stage 0 -> False" [preLate, transitionD wLate preLate, phaseANativeD cLateOk {pnStage = 0}, ws] (Returns (boolD False))
            , ProbeCase "cost: late continuation carried" [preLate, transitionD wLate preLate, phaseANativeD cLateOk, ws] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.phase_a_native_payload_control_is_bound.mint"
            ( plam $ \args ->
                pphaseANativeControlFromData (pat 2 args) $ \ctrl ->
                  pbool (pphaseANativePayloadControlIsBound (pat 0 args) (pat 1 args) ctrl (pint 3 args) (pint 4 args))
            )
            [ ProbeCase "stage 1 in [1, 8] -> True" [pre1, transitionD w1 pre1, phaseANativeD c1, I 1, I 8] (Returns (boolD True))
            , ProbeCase "late continuation stage 1 in [1, 3] -> True" [preLate, transitionD wLate preLate, phaseANativeD cLateOk, I 1, I 3] (Returns (boolD True))
            , ProbeCase "stage 1 below min_stage 2 -> False" [pre1, transitionD w1 pre1, phaseANativeD c1, I 2, I 8] (Returns (boolD False))
            , ProbeCase "stage 1 above max_stage 0 -> False" [pre1, transitionD w1 pre1, phaseANativeD c1, I 0, I 0] (Returns (boolD False))
            , ProbeCase "result /= -1 -> False" [pre2, transitionD w2 pre2, phaseANativeD c2, I 1, I 8] (Returns (boolD False))
            , ProbeCase "stage 9 in [1, 9] -> Fails in encoder" [pre1, transitionD w1 pre1, phaseANativeD c1 {pnStage = 9}, I 1, I 9] Fails
            , ProbeCase "cost: stage 1 payload bound" [pre1, transitionD w1 pre1, phaseANativeD c1, I 1, I 8] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.reset_phase_a_native_control.mint"
            (plam $ \args -> presetPhaseANativeControlData # pat 0 args # pat 1 args # pat 2 args # pat 3 args)
            [ ProbeCase "resets scan fields while preserving context & continuation" [phaseANativeD c1, I 5, I 2, I 1] (Returns (phaseANativeD cResetExpected))
            , ProbeCase "cost: reset control" [phaseANativeD c1, I 5, I 2, I 1] (Returns (phaseANativeD cResetExpected))
            ]
        ]

-- 4. Phase-A script preconditions (3 probes) ----------------------------------

preconditionsTests :: Ledger -> TestTree
preconditionsTests ledger =
  let fx = mkTxFixture sourceKindNormal [(3, field [h28 0x31, h28 0x32, h28 0x33])]
      obsComm = fx.fxFieldComms !! 3
      c = mkPreconditionsSpec fx
      cEmpty = c {prObsCnt = 0, prObsSeen = 0, prPrevObs = "", prContainsNonNat = 0}
      cZeroSeen = c {prObsSeen = 0, prPrevObs = ""}
      w = encodePreconditionsModel c
      wEmpty = encodePreconditionsModel cEmpty
      wZeroSeen = encodePreconditionsModel cZeroSeen
      pre = mkBaseState fx phasePhaseAScriptPreconditions 9 w
      preEmpty = mkBaseState fx phasePhaseAScriptPreconditions 9 wEmpty
      preZeroSeen = mkBaseState fx phasePhaseAScriptPreconditions 9 wZeroSeen
      encodeArgs x =
        [ B x.prCompact
        , B x.prWs
        , B x.prLengths
        , B x.prCtx
        , B x.prResSched
        , I x.prSignerCnt
        , B x.prSignerComm
        , boolD (x.prContainsNonNat == 1)
        , I x.prObsCnt
        , I x.prObsSeen
        , B x.prPrevObs
        ]
   in testGroup
        "witness (4. phase-A script preconditions)"
        [ probe
            ledger
            "vm_witness_phase_a_v1.encode_phase_a_script_preconditions_witness.mint"
            ( plam $ \args ->
                pbytesD
                  ( pencodePhaseAScriptPreconditionsWitness
                      (pbytes 0 args)
                      (pbytes 1 args)
                      (pbytes 2 args)
                      (pbytes 3 args)
                      (pbytes 4 args)
                      (pint 5 args)
                      (pbytes 6 args)
                      (pboolArg 7 args)
                      (pint 8 args)
                      (pint 9 args)
                      (pbytes 10 args)
                  )
            )
            [ ProbeCase "pins previous_observer before obs_count/obs_seen" (encodeArgs c) (Returns (B w))
            , ProbeCase "has_non_native=False empty prev_observer" (encodeArgs cEmpty) (Returns (B wEmpty))
            , ProbeCase "short 31B schedule hash -> Fails" (encodeArgs c {prResSched = bs 31 0x77}) Fails
            , ProbeCase "negative signer_count -> Fails" (encodeArgs c {prSignerCnt = -1}) Fails
            , ProbeCase "short 31B signer comm -> Fails" (encodeArgs c {prSignerComm = bs 31 0x88}) Fails
            , ProbeCase "negative obs_count -> Fails" (encodeArgs c {prObsCnt = -1}) Fails
            , ProbeCase "short 27B prev_observer -> Fails" (encodeArgs c {prPrevObs = bs 27 0x31}) Fails
            , ProbeCase "cost: preconditions witness" (encodeArgs c) (Returns (B w))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.phase_a_script_preconditions_control_from_witness.mint"
            (plam $ \args -> pphaseAScriptPreconditionsControlFromWitness (pbytes 0 args) pphaseAScriptPreconditionsControlToData)
            [ ProbeCase "roundtrip (pins wire/record swap)" [B w] (Returns (preconditionsD c))
            , ProbeCase "roundtrip empty" [B wEmpty] (Returns (preconditionsD cEmpty))
            , ProbeCase "invalid CBOR -> Fails" [B "\xff"] Fails
            , ProbeCase "cost: preconditions control" [B w] (Returns (preconditionsD c))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.phase_a_script_preconditions_control_is_bound.mint"
            ( plam $ \args ->
                pphaseAScriptPreconditionsControlFromData (pat 2 args) $ \ctrl ->
                  pbool (pphaseAScriptPreconditionsControlIsBound (pat 0 args) (pat 1 args) ctrl (pbytes 3 args))
            )
            [ ProbeCase "non-empty obs bound -> True" [pre, transitionD w pre, preconditionsD c, B obsComm] (Returns (boolD True))
            , ProbeCase "empty obs field bound -> True" [preEmpty, transitionD wEmpty preEmpty, preconditionsD cEmpty, B emptyFieldComm] (Returns (boolD True))
            , ProbeCase "non-empty field count=0 initial bound -> True" [preEmpty, transitionD wEmpty preEmpty, preconditionsD cEmpty, B obsComm] (Returns (boolD True))
            , ProbeCase "non-empty field seen=0 bound -> True" [preZeroSeen, transitionD wZeroSeen preZeroSeen, preconditionsD cZeroSeen, B obsComm] (Returns (boolD True))
            , ProbeCase "empty obs field with count=1 -> False" [pre, transitionD w pre, preconditionsD c, B emptyFieldComm] (Returns (boolD False))
            , ProbeCase "seen>0 with empty prev_observer -> False" [pre, transitionD w pre, preconditionsD c {prPrevObs = ""}, B obsComm] (Returns (boolD False))
            , ProbeCase "contains_non_native=2 -> False" [pre, transitionD w pre, preconditionsD c {prContainsNonNat = 2}, B obsComm] (Returns (boolD False))
            , ProbeCase "cost: non-empty obs bound" [pre, transitionD w pre, preconditionsD c, B obsComm] (Returns (boolD True))
            ]
        ]

-- 5. Resolution schedule & initial resolve-inputs (4 probes) ------------------

scheduleAndResolveTests :: Ledger -> TestTree
scheduleAndResolveTests ledger =
  let fx = mkTxFixture sourceKindNormal []
      inA = (h32 0x10, 0)
      inB = (h32 0x20, 5)
      inC = (h32 0x30, 1)
      inD = (h32 0x40, 2)
      inE = (h32 0x50, 1000)

      spends = [inD, inB, inA]
      refs = [inE, inC]
      -- Equal key appearing in both spend and ref pins sort stability (spend before ref)
      spendsDup = [inB, inA]
      refsDup = [inB, inC]

      keyA = encodeMidgardTxInputModel (h32 0x10) 0
      wInit = encodeResolveInitialModel fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor defaultCtxCbor 0 (h32 0x71) 2 (h32 0x72) (h32 0x73)
   in testGroup
        "witness (5. resolution schedule & resolve-inputs initial)"
        [ probe
            ledger
            "vm_witness_phase_a_v1.empty_resolution_schedule_hash.mint"
            (plam $ \_ -> pconstant (B emptyResolutionScheduleHash))
            [ ProbeCase "empty schedule hash" [] (Returns (B emptySchedHashModel))
            , ProbeCase "cost: empty schedule hash" [] (Returns (B emptySchedHashModel))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.resolution_schedule_node_hash.mint"
            (plam $ \args -> pbytesD (presolutionScheduleNodeHash # pint 0 args # pint 1 args # pbytes 2 args # pbytes 3 args))
            [ ProbeCase "spend node (0, 0)" [I 0, I 0, B keyA, B emptySchedHashModel] (Returns (B (schedNodeHashModel 0 0 keyA emptySchedHashModel)))
            , ProbeCase "ref node (1, 5)" [I 1, I 5, B keyA, B (h32 0xaa)] (Returns (B (schedNodeHashModel 1 5 keyA (h32 0xaa))))
            , ProbeCase "negative item_index (allowed by Aiken)" [I 0, I (-1), B "", B emptySchedHashModel] (Returns (B (schedNodeHashModel 0 (-1) "" emptySchedHashModel)))
            , ProbeCase "source_kind 2 -> Fails" [I 2, I 0, B keyA, B emptySchedHashModel] Fails
            , ProbeCase "source_kind -1 -> Fails" [I (-1), I 0, B keyA, B emptySchedHashModel] Fails
            , ProbeCase "short 31B next_hash -> Fails" [I 0, I 0, B keyA, B (bs 31 0xaa)] Fails
            , ProbeCase "cost: spend node" [I 0, I 0, B keyA, B emptySchedHashModel] (Returns (B (schedNodeHashModel 0 0 keyA emptySchedHashModel)))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.transaction_resolution_schedule_hash.mint"
            (plam $ \args -> pbytesD (ptransactionResolutionScheduleHash # (pasList # pat 0 args) # (pasList # pat 1 args)))
            [ ProbeCase "both empty -> empty hash" [List [], List []] (Returns (B emptySchedHashModel))
            , ProbeCase "1 spend only" [List [uncurry txInputD inA], List []] (Returns (B (txScheduleHashModel [inA] [])))
            , ProbeCase "1 ref only" [List [], List [uncurry txInputD inC]] (Returns (B (txScheduleHashModel [] [inC])))
            , ProbeCase "interleaved unsorted spends + refs (5 inputs)" [List (uncurry txInputD <$> spends), List (uncurry txInputD <$> refs)] (Returns (B (txScheduleHashModel spends refs)))
            , ProbeCase "equal key in spend and ref pins sort stability" [List (uncurry txInputD <$> spendsDup), List (uncurry txInputD <$> refsDup)] (Returns (B (txScheduleHashModel spendsDup refsDup)))
            , ProbeCase "short 31B tx_id -> Fails" [List [txInputD (bs 31 0x10) 0], List []] Fails
            , ProbeCase "output_index 65536 -> Fails" [List [txInputD (h32 0x10) 65_536], List []] Fails
            , ProbeCase "cost: 5 unsorted inputs" [List (uncurry txInputD <$> spends), List (uncurry txInputD <$> refs)] (Returns (B (txScheduleHashModel spends refs)))
            ]
        , probe
            ledger
            "vm_witness_phase_a_v1.encode_resolve_inputs_initial_witness.mint"
            ( plam $ \args ->
                pbytesD
                  ( pencodeResolveInputsInitialWitness
                      (pbytes 0 args)
                      (pbytes 1 args)
                      (pbytes 2 args)
                      (pbytes 3 args)
                      (pint 4 args)
                      (pbytes 5 args)
                      (pint 6 args)
                      (pbytes 7 args)
                      (pbytes 8 args)
                  )
            )
            [ ProbeCase "initial witness" [B fx.fxCompactCbor, B fx.fxWitnessSetCbor, B fx.fxLengthsCbor, B defaultCtxCbor, I 0, B (h32 0x71), I 2, B (h32 0x72), B (h32 0x73)] (Returns (B wInit))
            , ProbeCase "cursor -1 -> Fails" [B fx.fxCompactCbor, B fx.fxWitnessSetCbor, B fx.fxLengthsCbor, B defaultCtxCbor, I (-1), B (h32 0x71), I 2, B (h32 0x72), B (h32 0x73)] Fails
            , ProbeCase "short 31B rem_schedule -> Fails" [B fx.fxCompactCbor, B fx.fxWitnessSetCbor, B fx.fxLengthsCbor, B defaultCtxCbor, I 0, B (bs 31 0x71), I 2, B (h32 0x72), B (h32 0x73)] Fails
            , ProbeCase "signer_count -1 -> Fails" [B fx.fxCompactCbor, B fx.fxWitnessSetCbor, B fx.fxLengthsCbor, B defaultCtxCbor, I 0, B (h32 0x71), I (-1), B (h32 0x72), B (h32 0x73)] Fails
            , ProbeCase "short 31B signer_comm -> Fails" [B fx.fxCompactCbor, B fx.fxWitnessSetCbor, B fx.fxLengthsCbor, B defaultCtxCbor, I 0, B (h32 0x71), I 2, B (bs 31 0x72), B (h32 0x73)] Fails
            , ProbeCase "short 31B res_schedule -> Fails" [B fx.fxCompactCbor, B fx.fxWitnessSetCbor, B fx.fxLengthsCbor, B defaultCtxCbor, I 0, B (h32 0x71), I 2, B (h32 0x72), B (bs 31 0x73)] Fails
            , ProbeCase "cost: initial witness" [B fx.fxCompactCbor, B fx.fxWitnessSetCbor, B fx.fxLengthsCbor, B defaultCtxCbor, I 0, B (h32 0x71), I 2, B (h32 0x72), B (h32 0x73)] (Returns (B wInit))
            ]
        ]

-- 6-8. Post-resolve codecs (11 probes) ----------------------------------------

postResolveTests :: Ledger -> TestTree
postResolveTests ledger =
  let fx = mkTxFixture sourceKindNormal [(8, field [bs 40 0x81])]
      fxForced = mkTxFixture sourceKindForced []
      nc = mkDefaultNativeControl fx
      ncForced = mkDefaultNativeControl fxForced
      ssD = scriptSourcesControlD nc

      acc = ValueAccSpec (-500_000) (h32 0x84) 5 3
      vm = mkValueAndMintSpec nc
      vmCbor = encodeValueAndMintControlModel vm
      vmInitCbor = encodeValueAndMintWitnessModel nc

      -- Tamper only the embedded ValueAccumulator CBOR to pin every guard in value_accumulator_from_cbor
      mkVmWithAccCbor accCbor =
        "\x8b"
          <> defBytes (encodeNativeControlModel nc)
          <> cborInt 2
          <> defBytes (h32 0x81)
          <> cborInt 1
          <> cborInt 3
          <> defBytes (h32 0x82)
          <> defBytes (h32 0x83)
          <> cborInt 2
          <> cborInt 4
          <> cborInt 1
          <> defBytes accCbor
      accBadRootCbor = "\x84\x00" <> defBytes (bs 31 0x84) <> "\x00\x00"
      accTooManyEntriesCbor = "\x84\x00" <> defBytes (h32 0x84) <> cborInt 16_385 <> "\x00"
      accNonzeroExceedsCbor = "\x84\x00" <> defBytes (h32 0x84) <> cborInt 2 <> cborInt 3
      accNonCanonCbor = "\x9f\x00" <> defBytes (h32 0x84) <> "\x00\x00\xff"

      cekCore = mkCekWitnessSpec nc
      cekContext = cekCore {ckActiveHash = "", ckCtxCtrl = "\x80", ckProgHash = "", ckPurpKind = -1, ckPurpIdx = -1}
      cekSelect = cekContext {ckCtxCtrl = "", ckExecCur = 1}
      cekFinish = cekSelect {ckExecCur = nc.ncExecutionCount}
      cekForced = (mkCekWitnessSpec ncForced) {ckExecCur = 0}

      wCekCore = encodeCekWitnessModel cekCore
      wCekFinish = encodeCekWitnessModel cekFinish
      wCekForced = encodeCekWitnessModel cekForced
      preCekCore = mkBaseState fx phaseCek 30 wCekCore
      preCekFinish = mkBaseState fx phaseCek 31 wCekFinish
      preCekForced = mkBaseState fxForced phaseCek 30 wCekForced
   in testGroup
        "witness (6-8. native handoff, value & mint, CEK control)"
        [ probe
            ledger
            "vm_witness_post_v1.encode_native_scripts_witness_v1.mint"
            (plam $ \args -> pbytesD (pencodeNativeScriptsWitnessV1 # pat 0 args # pint 1 args # pint 2 args))
            [ ProbeCase "cursor=0 bitmap=0" [ssD, I 0, I 0] (Returns (B (encodeNativeControlModel nc {ncExecutionCursor = 0, ncLanguageBitmap = 0})))
            , ProbeCase "cursor=2 bitmap=3" [ssD, I 2, I 3] (Returns (B (encodeNativeControlModel nc {ncExecutionCursor = 2, ncLanguageBitmap = 3})))
            , ProbeCase "cursor=-1 -> Fails" [ssD, I (-1), I 0] Fails
            , ProbeCase "cursor=3 > execution_count -> Fails" [ssD, I 3, I 0] Fails
            , ProbeCase "bitmap=4 -> Fails" [ssD, I 0, I 4] Fails
            , ProbeCase "bitmap=-1 -> Fails" [ssD, I 0, I (-1)] Fails
            , ProbeCase "cost: cursor=2 bitmap=3" [ssD, I 2, I 3] (Returns (B (encodeNativeControlModel nc {ncExecutionCursor = 2, ncLanguageBitmap = 3})))
            ]
        , probe
            ledger
            "vm_witness_post_v1.encode_value_accumulator_v1.mint"
            (plam $ \args -> pbytesD (pencodeValueAccumulatorData # pat 0 args))
            [ ProbeCase "initial accumulator" [valueAccD initValueAccSpec] (Returns (B (encodeValueAccModel initValueAccSpec)))
            , ProbeCase "negative lovelace delta" [valueAccD acc] (Returns (B (encodeValueAccModel acc)))
            , ProbeCase "cost: negative lovelace delta" [valueAccD acc] (Returns (B (encodeValueAccModel acc)))
            ]
        , probe
            ledger
            "vm_witness_post_v1.encode_value_and_mint_control_v1.mint"
            (plam $ \args -> pvalueAndMintControlFromData (pat 0 args) (pbytesD . pencodeValueAndMintControlV1))
            [ ProbeCase "populated control" [valueAndMintD vm] (Returns (B vmCbor))
            , ProbeCase "cost: populated control" [valueAndMintD vm] (Returns (B vmCbor))
            ]
        , probe
            ledger
            "vm_witness_post_v1.value_and_mint_control_from_witness.mint"
            (plam $ \args -> pvalueAndMintControlFromWitness (pbytes 0 args) pvalueAndMintControlToData)
            [ ProbeCase "roundtrip populated" [B vmCbor] (Returns (valueAndMintD vm))
            , ProbeCase "roundtrip initial witness" [B vmInitCbor] (Returns (valueAndMintD (ValueAndMintSpec nc 0 emptySchedHashModel 0 0 noRejectionCodeHash emptySchedHashModel 0 0 0 initValueAccSpec)))
            , ProbeCase "acc 31B asset_root -> Fails" [B (mkVmWithAccCbor accBadRootCbor)] Fails
            , ProbeCase "acc asset_entry_count 16385 -> Fails" [B (mkVmWithAccCbor accTooManyEntriesCbor)] Fails
            , ProbeCase "acc nonzero > entry_count -> Fails" [B (mkVmWithAccCbor accNonzeroExceedsCbor)] Fails
            , ProbeCase "acc non-canonical indefinite CBOR -> Fails" [B (mkVmWithAccCbor accNonCanonCbor)] Fails
            , ProbeCase "invalid outer CBOR -> Fails" [B "\xff"] Fails
            , ProbeCase "cost: populated control" [B vmCbor] (Returns (valueAndMintD vm))
            ]
        , probe
            ledger
            "vm_witness_post_v1.initial_value_accumulator.mint"
            (plam $ \_ -> pinitialValueAccumulatorData)
            [ ProbeCase "initial accumulator" [] (Returns (valueAccD initValueAccSpec))
            , ProbeCase "cost: initial accumulator" [] (Returns (valueAccD initValueAccSpec))
            ]
        , probe
            ledger
            "vm_witness_post_v1.encode_value_and_mint_witness_v1.mint"
            (plam $ \args -> pnativeScriptsControlFromData (pat 0 args) (pbytesD . pencodeValueAndMintWitnessV1))
            [ ProbeCase "initial value_and_mint witness" [nativeControlD nc] (Returns (B vmInitCbor))
            , ProbeCase "cost: initial value_and_mint witness" [nativeControlD nc] (Returns (B vmInitCbor))
            ]
        , probe
            ledger
            "vm_witness_post_v1.cek_witness_control_v1.mint"
            (plam $ \args -> pcekWitnessControlV1 (pat 0 args) pcekWitnessControlToData)
            [ ProbeCase "roundtrip core step" [transitionD wCekCore preCekCore] (Returns (cekWitnessD cekCore))
            , ProbeCase "roundtrip finish step" [transitionD wCekFinish preCekFinish] (Returns (cekWitnessD cekFinish))
            , ProbeCase "invalid CBOR -> Fails" [transitionD "\xff" preCekCore] Fails
            , ProbeCase "cost: core step control" [transitionD wCekCore preCekCore] (Returns (cekWitnessD cekCore))
            ]
        , probe
            ledger
            "vm_witness_post_v1.cek_witness_is_well_formed_v1.mint"
            ( plam $ \args ->
                pcekWitnessControlFromData (pat 2 args) $ \cek ->
                  pbool (pcekWitnessIsWellFormedV1 (pat 0 args) (pat 1 args) cek)
            )
            [ ProbeCase "normal core step well-formed -> True" [preCekCore, transitionD wCekCore preCekCore, cekWitnessD cekCore] (Returns (boolD True))
            , ProbeCase "forced tx well-formed -> True" [preCekForced, transitionD wCekForced preCekForced, cekWitnessD cekForced] (Returns (boolD True))
            , ProbeCase "wrong pre.tx_id -> Fails (eager verify_tx_proof_source)" [stateD (StateSpec (h32 0xee) fx.fxTxComm (hashValidationContext defaultCtxCbor) sourceKindNormal (h32 0xaa) phaseCek 30 (hashWorkWitness phaseCek 30 wCekCore) verdictPending noRejectionCodeHash), transitionD wCekCore preCekCore, cekWitnessD cekCore] Fails
            , ProbeCase "wrong pre.tx_commitment -> False" [stateD (StateSpec fx.fxTxId (h32 0xee) (hashValidationContext defaultCtxCbor) sourceKindNormal (h32 0xaa) phaseCek 30 (hashWorkWitness phaseCek 30 wCekCore) verdictPending noRejectionCodeHash), transitionD wCekCore preCekCore, cekWitnessD cekCore] (Returns (boolD False))
            , ProbeCase "native control cursor /= count -> False" [preCekCore, transitionD (encodeCekWitnessModel cekCore {ckNatCtrl = nc {ncExecutionCursor = 1}}) preCekCore, cekWitnessD cekCore {ckNatCtrl = nc {ncExecutionCursor = 1}}] (Returns (boolD False))
            , ProbeCase "cek.execution_cursor > count -> False" [preCekCore, transitionD wCekCore preCekCore, cekWitnessD cekCore {ckExecCur = 3}] (Returns (boolD False))
            , ProbeCase "negative completed_cpu -> False" [preCekCore, transitionD wCekCore preCekCore, cekWitnessD cekCore {ckCompCpu = -1}] (Returns (boolD False))
            , ProbeCase "non-canonical indefinite witness -> False" [preCekCore, transitionD ("\x9f" <> BS.drop 1 wCekCore <> "\xff") preCekCore, cekWitnessD cekCore] (Returns (boolD False))
            , ProbeCase "cost: normal core step well-formed" [preCekCore, transitionD wCekCore preCekCore, cekWitnessD cekCore] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_witness_post_v1.cek_control_is_finish_v1.mint"
            (plam $ \args -> pbool (pcekControlDataIsFinishV1 # pat 0 args))
            [ ProbeCase "finish -> True" [cekWitnessD cekFinish] (Returns (boolD True))
            , ProbeCase "execution selection -> False" [cekWitnessD cekSelect] (Returns (boolD False))
            , ProbeCase "context step -> False" [cekWitnessD cekContext] (Returns (boolD False))
            , ProbeCase "core step -> False" [cekWitnessD cekCore] (Returns (boolD False))
            , ProbeCase "cost: finish" [cekWitnessD cekFinish] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_witness_post_v1.cek_control_is_execution_selection_v1.mint"
            (plam $ \args -> pbool (pcekControlDataIsExecutionSelectionV1 # pat 0 args))
            [ ProbeCase "execution selection -> True" [cekWitnessD cekSelect] (Returns (boolD True))
            , ProbeCase "finish -> False" [cekWitnessD cekFinish] (Returns (boolD False))
            , ProbeCase "context step -> False" [cekWitnessD cekContext] (Returns (boolD False))
            , ProbeCase "core step -> False" [cekWitnessD cekCore] (Returns (boolD False))
            , ProbeCase "cost: execution selection" [cekWitnessD cekSelect] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_witness_post_v1.cek_control_is_context_step_v1.mint"
            (plam $ \args -> pbool (pcekControlDataIsContextStepV1 # pat 0 args))
            [ ProbeCase "context step -> True" [cekWitnessD cekContext] (Returns (boolD True))
            , ProbeCase "finish -> False" [cekWitnessD cekFinish] (Returns (boolD False))
            , ProbeCase "execution selection -> False" [cekWitnessD cekSelect] (Returns (boolD False))
            , ProbeCase "core step -> False" [cekWitnessD cekCore] (Returns (boolD False))
            , ProbeCase "cost: context step" [cekWitnessD cekContext] (Returns (boolD True))
            ]
        , probe
            ledger
            "vm_witness_post_v1.cek_control_is_core_step_v1.mint"
            (plam $ \args -> pbool (pcekControlDataIsCoreStepV1 # pat 0 args))
            [ ProbeCase "core step -> True" [cekWitnessD cekCore] (Returns (boolD True))
            , ProbeCase "finish -> False" [cekWitnessD cekFinish] (Returns (boolD False))
            , ProbeCase "execution selection -> False" [cekWitnessD cekSelect] (Returns (boolD False))
            , ProbeCase "context step -> False" [cekWitnessD cekContext] (Returns (boolD False))
            , ProbeCase "cost: core step" [cekWitnessD cekCore] (Returns (boolD True))
            ]
        ]
