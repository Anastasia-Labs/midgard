{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @no_input@ and @no_reference_input@ (P040:
@step_01@–@step_04@; steps 01, 03, and 04 are byte-identical across both
families while step 02 differs in @field_index@ 0 vs 1).
-}
module Validators.FaultProofs.InputExistence (tests) where

import Data.ByteString (ByteString)
import Data.Word (Word8)
import Kernels.NativeTxSupport (blake)
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.InputExistence (inputNotFoundReasonTag)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  none,
  purposeCases,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 0x28]

-- Inputs & reasons ------------------------------------------------------------

inp0TxId, inp1TxId, ref0TxId :: ByteString
inp0TxId = bytes 32 0x11
inp1TxId = bytes 32 0x12
ref0TxId = bytes 32 0x22

inp0Data, inp1Data, ref0Data :: Data
inp0Data = Constr 0 [B inp0TxId, I 0]
inp1Data = Constr 0 [B inp1TxId, I 1]
ref0Data = Constr 0 [B ref0TxId, I 0]

inputNotFoundReason :: Integer -> Integer -> Data
inputNotFoundReason sk idx = Constr inputNotFoundReasonTag [I sk, I idx]

spendSignerReason :: Integer -> Data
spendSignerReason idx = Constr 23 [I idx]

feeReason, netIdReason, outNonCanonReason, validityExclReason :: Data
feeReason = Constr 6 []
netIdReason = Constr 5 []
outNonCanonReason = Constr 25 [I 0]
validityExclReason = Constr 17 []

-- Fixtures --------------------------------------------------------------------

txBase, txNet1, txNet255, txInvalid :: TxFixture
txBase =
  mkTxFixture
    baseBody
      { bInputs = [inputItem inp0TxId 0, inputItem inp1TxId 1]
      , bRefInputs = [inputItem ref0TxId 0]
      }
txNet1 = mkTxFixture txBase.tfSpec {bNetworkId = 1}
txNet255 = mkTxFixture txBase.tfSpec {bNetworkId = 255}
txInvalid = mkTxFixture txBase.tfSpec {bValidityCode = 1}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7e

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x74), I 9]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

-- State constructors ----------------------------------------------------------

compactViewData :: TxFixture -> Maybe Integer -> Data
compactViewData tf mVal =
  Constr 0 [tf.tfBodyData, B tf.tfWitnessSetHash, maybe none (some . I) mVal]

sourceStateD :: Data -> Data -> TxFixture -> Maybe Integer -> Data
sourceStateD subj hdr tf mVal = Constr 0 [subj, hdr, compactViewData tf mVal]

selectedStateD :: Data -> Data -> TxFixture -> Maybe Integer -> Integer -> Integer -> Data -> Data -> Integer -> Data
selectedStateD subj hdr tf mVal sk idx selOpt clmOpt stepIdx =
  Constr 0 [subj, hdr, compactViewData tf mVal, I sk, I idx, selOpt, clmOpt, I stepIdx]

ledgerStateD :: Data -> TxFixture -> Maybe Integer -> Bool -> Integer -> Integer -> Data -> Data -> ByteString -> Data
ledgerStateD subj tf mVal bodyNetMismatch sk idx selOpt clmOpt preRoot =
  Constr 0 [subj, compactViewData tf mVal, Constr 0 [boolD bodyNetMismatch], I sk, I idx, selOpt, clmOpt, B preRoot]

-- Header with event-to-step and transition-trace roots ------------------------

mkTraceHeader :: ByteString -> Integer -> ByteString -> Integer -> ByteString -> ByteString -> Integer -> Data
mkTraceHeader txRoot txCnt forcedRoot forcedCnt tracePhas eventPhas stepCnt =
  Constr
    0
    [ B (bytes 32 0x90) -- 0 prev_utxos_root (distinct from event pre_root)
    , B emptyRoot -- 1 utxos_root
    , B emptyRoot -- 2 withdrawals_root
    , B (countedRoot 1 forcedRoot forcedCnt) -- 3 forced_transactions_root
    , B (countedRoot 2 txRoot txCnt) -- 4 transactions_root
    , B emptyRoot -- 5 deposits_root
    , B (countedRoot 4 tracePhas stepCnt) -- 6 transition_trace_root
    , B (countedRoot 5 eventPhas stepCnt) -- 7 event_to_step_root
    , B emptyRoot -- 8 validation_traces_root
    , I 0 -- 9 withdrawal_count
    , I forcedCnt -- 10 forced_transaction_count
    , I txCnt -- 11 l2_transaction_count
    , I 0 -- 12 deposit_count
    , I stepCnt -- 13 total_event_count
    , I stepCnt -- 14 transition_step_count
    , I 0 -- 15 validation_trace_count
    , I 1_000 -- 16 start_time
    , I 2_000 -- 17 end_time
    , I 10 -- 18 block_slot
    , I 0 -- 19 expected_network_id
    , I 44 -- 20 min_fee_a
    , I 155_381 -- 21 min_fee_b
    , I 0 -- 22 total_fees
    , B (hash28 0x00) -- 23 prev_header_hash
    , B (hash28 0x01) -- 24 operator_vkey
    , I 1 -- 25 protocol_version
    ]

phasPurposeL, pexcludesPurposeL, chunkPurposeL :: ScriptPurpose
phasPurposeL = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash)))
pexcludesPurposeL = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.pexcludesValidatorHash)))
chunkPurposeL = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash)))

-- Step 01 cases ---------------------------------------------------------------

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      accSt = sourceStateD (acceptedSubject txBase.tfTxId) hdrAcc txBase (Just 0)
      (txDir, inclDir) = acceptedBlockTx cat4 hdrAcc txBase txPhasRoot none accSt
      (txChk, inclChk) = acceptedChunkedBlockTx cat4 hdrAcc txBase txPhasRoot none accSt
      invSt = sourceStateD (acceptedSubject txInvalid.tfTxId) hdrAcc txInvalid (Just 1)
      (txInv, inclInv) = acceptedBlockTx cat4 hdrAcc txInvalid txPhasRoot none invSt
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txBase Nothing)
      (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txBase (Just (inputNotFoundReason 0 0)))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFR = headerDataFor emptyRoot 0 fRootR 1 10 44 155_381
      stFV = sourceStateD (forcedSubject txBase.tfTxId forcedKeyBytes Nothing) hdrFV txBase Nothing
      stFR = sourceStateD (forcedSubject txBase.tfTxId forcedKeyBytes (Just (inputNotFoundReason 0 0))) hdrFR txBase Nothing
      (txFV, srcFV) = forcedContinueTx cat4 hdrFV fMemV none stFV
      (txFR, srcFR) = forcedContinueTx cat4 hdrFR fMemR none stFR
      (txPrior, _) = forcedContinueTx cat4 hdrFV fMemV (some (I 0)) stFV
      contRed s = Constr 1 [Constr 0 [s]]
      nameAcc = threadNameFor cat4 hdrAcc
   in [ spend (step1Params threadCs) "AcceptedSource: direct phas" Accept txDir (contRed (acceptedSourceArg inclDir))
      , spend (step1Params threadCs) "AcceptedSource: published-chunk" Accept txChk (contRed (acceptedSourceArg inclChk))
      , spend (step1Params threadCs) "AcceptedSource: TxIsInvalid rejected" Reject txInv (contRed (acceptedSourceArg inclInv))
      , spend (step1Params threadCs) "ForcedSource: valid leaf" Accept txFV (contRed srcFV)
      , spend (step1Params threadCs) "ForcedSource: rejected leaf" Accept txFR (contRed srcFR)
      , spend (step1Params threadCs) "ForcedSource: populated prior state rejected" Reject txPrior (contRed srcFV)
      ]
        <> cancelCases step1Params nameAcc none
        <> continueCases "continue" (step1Params threadCs) threadCs nameAcc txDir (acceptedContinueRed txBase txPhasRoot contRed)

-- Step 02 cases (parameterized by fieldIndex 0 = spend, 1 = reference) --------

step02Params :: CurrencySymbol -> [Data]
step02Params thread = [B nextHash, B (symbolBytes thread), B fpPolicy]

step02Cases :: Integer -> [Case]
step02Cases fieldIdx =
  let otherField = 1 - fieldIdx
      accSubj = acceptedSubject txBase.tfTxId
      evKeyAcc = Constr 2 [B txBase.tfTxId]
      evValAcc = Constr 0 [I 0, Constr 2 []]
      evPhasAcc = singleLeafRoot (serialise evKeyAcc) (serialise evValAcc)
      hdrAcc = mkTraceHeader txPhasRoot 1 emptyRoot 0 emptyRoot evPhasAcc 1
      nameAcc = threadNameFor cat4 hdrAcc
      evMemAcc = Constr 0 [B evPhasAcc, evKeyAcc, evValAcc, Constr 0 [List []]]
      evMemAccChunk = Constr 0 [B evPhasAcc, evKeyAcc, evValAcc, Constr 1 [Constr 0 [List [I 0]]]]
      evKeyFrc = Constr 1 [forcedKey]
      evValFrc = Constr 0 [I 0, Constr 1 []]
      evPhasFrc = singleLeafRoot (serialise evKeyFrc) (serialise evValFrc)
      hdrFrc = mkTraceHeader emptyRoot 0 (bytes 32 0x70) 1 emptyRoot evPhasFrc 1
      nameFrc = threadNameFor cat4 hdrFrc
      evMemFrc = Constr 0 [B evPhasFrc, evKeyFrc, evValFrc, Constr 0 [List []]]

      openObsNormal = bodyOpening txBase.tfCompactNormal (Constr 0 [B (txBase.tfFields !! fromInteger fieldIdx)])
      openOtherNormal = bodyOpening txBase.tfCompactNormal (Constr 0 [B (txBase.tfFields !! fromInteger otherField)])
      openObsForced = bodyOpening txBase.tfCompactForced (Constr 0 [B (txBase.tfFields !! fromInteger fieldIdx)])
      openOtherForced = bodyOpening txBase.tfCompactForced (Constr 0 [B (txBase.tfFields !! fromInteger otherField)])
      obsFirstData = if fieldIdx == 0 then inp0Data else ref0Data
      otherFirstData = if fieldIdx == 0 then ref0Data else inp0Data

      mkTx name inSt outSt evPhas k v =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut nextHash name (stepDatum (some outSt))]
          , signatories = [prover]
          , withdrawals = [(ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash)), 0)]
          , redeemers = [(phasPurposeL, List [B evPhas, B (serialise k), B (serialise v), List []])]
          }
      mkChunkTx name inSt outSt evPhas k v =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut nextHash name (stepDatum (some outSt))]
          , signatories = [prover]
          , withdrawals = [(ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash)), 0)]
          , redeemers = [(chunkPurposeL, Constr 0 [Constr 0 [], B evPhas, B (serialise k), B (blake (serialise v)), List [I 0]])]
          }
      red inIdx outIdx op selIdx clmOp evMem = Constr 1 [Constr 0 [I inIdx, I outIdx, op, I selIdx, clmOp, evMem]]

      inAcc = sourceStateD accSubj hdrAcc txBase (Just 0)
      outAcc = selectedStateD accSubj hdrAcc txBase (Just 0) fieldIdx 0 (some obsFirstData) none 0
      txAcc = mkTx nameAcc inAcc outAcc evPhasAcc evKeyAcc evValAcc
      txAccChunk = mkChunkTx nameAcc inAcc outAcc evPhasAcc evKeyAcc evValAcc

      -- Forced rejection: out-of-range index matching InputNotFound -> selected_input = None
      frcOobSubj = forcedSubject txBase.tfTxId forcedKeyBytes (Just (inputNotFoundReason fieldIdx 5))
      inFrcOob = sourceStateD frcOobSubj hdrFrc txBase Nothing
      outFrcOob = selectedStateD frcOobSubj hdrFrc txBase Nothing fieldIdx 5 none none 0
      txFrcOob = mkTx nameFrc inFrcOob outFrcOob evPhasFrc evKeyFrc evValFrc

      -- Forced rejection: out-of-domain source_kind (99) permits negative index -1
      frcKindOobSubj = forcedSubject txBase.tfTxId forcedKeyBytes (Just (inputNotFoundReason 99 0))
      inFrcKindOob = sourceStateD frcKindOobSubj hdrFrc txBase Nothing
      outFrcKindOob = selectedStateD frcKindOobSubj hdrFrc txBase Nothing fieldIdx (-1) none none 0
      txFrcKindOob = mkTx nameFrc inFrcKindOob outFrcKindOob evPhasFrc evKeyFrc evValFrc

      -- Forced rejection: cross-field claimed input reopens other field via claimed_inputs_opening
      frcCrossSubj = forcedSubject txBase.tfTxId forcedKeyBytes (Just (inputNotFoundReason otherField 0))
      inFrcCross = sourceStateD frcCrossSubj hdrFrc txBase Nothing
      outFrcCross = selectedStateD frcCrossSubj hdrFrc txBase Nothing fieldIdx 0 (some obsFirstData) (some otherFirstData) 0
      txFrcCross = mkTx nameFrc inFrcCross outFrcCross evPhasFrc evKeyFrc evValFrc

      -- Forced rejection: same-field claimed input reuses observed view, requires claimed_inputs_opening == None
      sameIdx = if fieldIdx == 0 then 1 else 0
      sameItemData = if fieldIdx == 0 then inp1Data else ref0Data
      frcSameSubj = forcedSubject txBase.tfTxId forcedKeyBytes (Just (inputNotFoundReason fieldIdx sameIdx))
      inFrcSame = sourceStateD frcSameSubj hdrFrc txBase Nothing
      outFrcSame = selectedStateD frcSameSubj hdrFrc txBase Nothing fieldIdx 0 (some obsFirstData) (some sameItemData) 0
      txFrcSame = mkTx nameFrc inFrcSame outFrcSame evPhasFrc evKeyFrc evValFrc

      contRed edit tx =
        let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
         in red i o openObsNormal 0 none evMemAcc
   in [ spend (step02Params threadCs) "accepted: selects input 0 (direct)" Accept txAcc (red 0 0 openObsNormal 0 none evMemAcc)
      , spend (step02Params threadCs) "accepted: selects input 0 (chunked)" Accept txAccChunk (red 0 0 openObsNormal 0 none evMemAccChunk)
      , spend (step02Params threadCs) "accepted: out-of-range index rejected" Reject txAcc (red 0 0 openObsNormal 5 none evMemAcc)
      , spend (step02Params threadCs) "accepted: negative index rejected" Reject txAcc (red 0 0 openObsNormal (-1) none evMemAcc)
      , spend (step02Params threadCs) "accepted: wrong field preimage rejected" Reject txAcc (red 0 0 openOtherNormal 0 none evMemAcc)
      , spend (step02Params threadCs) "accepted: unexpected claimed_inputs_opening rejected" Reject txAcc (red 0 0 openObsNormal 0 (some openOtherNormal) evMemAcc)
      , spend (step02Params threadCs) "forced: InputNotFound out-of-range index -> selected_input None" Accept txFrcOob (red 0 0 openObsForced 5 none evMemFrc)
      , spend (step02Params threadCs) "forced: InputNotFound out-of-domain source_kind permits negative index" Accept txFrcKindOob (red 0 0 openObsForced (-1) none evMemFrc)
      , spend (step02Params threadCs) "forced: cross-field claimed_inputs_opening populates claimed_input" Accept txFrcCross (red 0 0 openObsForced 0 (some openOtherForced) evMemFrc)
      , spend (step02Params threadCs) "forced: cross-field missing claimed_inputs_opening rejected" Reject txFrcCross (red 0 0 openObsForced 0 none evMemFrc)
      , spend (step02Params threadCs) "forced: same-field claimed input reuses view" Accept txFrcSame (red 0 0 openObsForced 0 none evMemFrc)
      , spend (step02Params threadCs) "forced: same-field extra claimed_inputs_opening rejected" Reject txFrcSame (red 0 0 openObsForced 0 (some openObsForced) evMemFrc)
      ]
        <> cancelCases step02Params nameAcc (some inAcc)
        <> continueCases "continue" (step02Params threadCs) threadCs nameAcc txAcc contRed

-- Step 03 cases ---------------------------------------------------------------

step03Params :: CurrencySymbol -> [Data]
step03Params thread = [B nextHash, B (symbolBytes thread)]

step03Cases :: [Case]
step03Cases =
  let preRoot = bytes 32 0xaa
      postRoot = bytes 32 0xbb
      mkCase tf bodyMismatch =
        let subj = acceptedSubject tf.tfTxId
            evKey = Constr 2 [B tf.tfTxId]
            stepVal = Constr 0 [I 1, I 0, evKey, Constr 2 [], B preRoot, B postRoot, I 0, I 0]
            tracePhas = singleLeafRoot (serialise (I 0)) (serialise stepVal)
            hdr = mkTraceHeader txPhasRoot 1 emptyRoot 0 tracePhas emptyRoot 1
            name = threadNameFor cat4 hdr
            inSt = selectedStateD subj hdr tf (Just 0) 0 0 (some inp0Data) none 0
            outSt = ledgerStateD subj tf (Just 0) bodyMismatch 0 0 (some inp0Data) none preRoot
            mem = Constr 0 [B tracePhas, I 0, stepVal, Constr 0 [List []]]
            tx =
              emptyTx
                { inputs = [threadIn name (stepDatum (some inSt))]
                , outputs = [nextOut nextHash name (stepDatum (some outSt))]
                , signatories = [prover]
                , withdrawals = [(ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash)), 0)]
                , redeemers = [(phasPurposeL, List [B tracePhas, B (serialise (I 0)), B (serialise stepVal), List []])]
                }
         in (name, inSt, mem, tx)
      (name0, inSt0, mem0, tx0) = mkCase txBase False
      (_, _, mem1, tx1) = mkCase txNet1 True
      (_, _, mem255, tx255) = mkCase txNet255 False
      (_, _, memTamper, txTamper) = mkCase txNet1 False
      -- Forwarding block header's prev_utxos_root instead of event pre_root
      subj0 = acceptedSubject txBase.tfTxId
      txWrongRoot =
        let outBad = ledgerStateD subj0 txBase (Just 0) False 0 0 (some inp0Data) none (bytes 32 0x90)
         in tx0 {outputs = [nextOut nextHash name0 (stepDatum (some outBad))]}
      red i o m = Constr 1 [Constr 0 [I i, I o, m]]
      contRed edit tx =
        let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
         in red i o mem0
   in [ spend (step03Params threadCs) "expected network_id 0 -> mismatch False" Accept tx0 (red 0 0 mem0)
      , spend (step03Params threadCs) "foreign network_id 1 -> mismatch True" Accept tx1 (red 0 0 mem1)
      , spend (step03Params threadCs) "absent network_id 255 -> mismatch False" Accept tx255 (red 0 0 mem255)
      , spend (step03Params threadCs) "tampered network_order_context rejected" Reject txTamper (red 0 0 memTamper)
      , spend (step03Params threadCs) "header prev_utxos_root instead of event pre_root rejected" Reject txWrongRoot (red 0 0 mem0)
      ]
        <> cancelCases step03Params name0 (some inSt0)
        <> continueCases "continue" (step03Params threadCs) threadCs name0 tx0 contRed

-- Step 04 cases ---------------------------------------------------------------

step04Params :: Roles -> [Data]
step04Params r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy)]

step04Cases :: [Case]
step04Cases =
  let name = threadNameFor cat4 (headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381)
      key0 = inputItem inp0TxId 0
      valBytes = "\xd8\x79\x80"
      valHash = blake valBytes
      presentRoot = singleLeafRoot key0 valBytes

      evOutOfDomain = Constr 0 []
      evPresent vh = Constr 1 [B vh, List []]
      evAbsentDirect = Constr 2 [Constr 0 [List []]]
      evAbsentChunk = Constr 2 [Constr 1 [Constr 0 [List [I 0]]]]

      mkRed i o m ev = Constr 1 [Constr 0 [I i, I o, I m, ev]]

      mkDirectAbsentTx st =
        let base = finalizeBaseTx name (some st) []
            tx =
              base
                { withdrawals = [(ScriptCredential (ScriptHash (toBuiltin preprodTesting.pexcludesValidatorHash)), 0)]
                , redeemers = (pexcludesPurposeL, List [B emptyRoot, B key0, List []]) : base.redeemers
                }
         in (tx, mkRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)) evAbsentDirect)

      mkChunkAbsentTx st =
        let base = finalizeBaseTx name (some st) []
            claim = Constr 0 [Constr 1 [], B emptyRoot, B key0, B (bytes 32 0), List [I 0]]
            tx =
              base
                { withdrawals = [(ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash)), 0)]
                , redeemers = (chunkPurposeL, claim) : base.redeemers
                }
         in (tx, mkRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)) evAbsentChunk)

      mkPlainTx st ev =
        let tx = finalizeBaseTx name (some st) []
         in (tx, mkRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)) ev)

      accSubj = acceptedSubject txBase.tfTxId
      frcValidSubj = forcedSubject txBase.tfTxId forcedKeyBytes Nothing
      frcSameNotFound = forcedSubject txBase.tfTxId forcedKeyBytes (Just (inputNotFoundReason 0 0))
      frcOtherIdxNotFound = forcedSubject txBase.tfTxId forcedKeyBytes (Just (inputNotFoundReason 0 1))
      frcOtherFieldNotFound = forcedSubject txBase.tfTxId forcedKeyBytes (Just (inputNotFoundReason 1 0))
      frcLaterPhase = forcedSubject txBase.tfTxId forcedKeyBytes (Just outNonCanonReason)
      frcEarlierPhase = forcedSubject txBase.tfTxId forcedKeyBytes (Just feeReason)
      frcNetMismatch = forcedSubject txBase.tfTxId forcedKeyBytes (Just netIdReason)
      frcValExcl = forcedSubject txBase.tfTxId forcedKeyBytes (Just validityExclReason)
      frcSpendSigner = forcedSubject txBase.tfTxId forcedKeyBytes (Just (spendSignerReason 0))

      stAccAbs = ledgerStateD accSubj txBase (Just 0) False 0 0 (some inp0Data) none emptyRoot
      (txAccDir, rAccDir) = mkDirectAbsentTx stAccAbs
      (txAccChk, rAccChk) = mkChunkAbsentTx stAccAbs

      stFrcValidAbs = ledgerStateD frcValidSubj txBase Nothing False 0 0 (some inp0Data) none emptyRoot
      (txFrcValidAbs, rFrcValidAbs) = mkDirectAbsentTx stFrcValidAbs

      -- Honest rejection: same InputNotFound(0,0) -> Absent refused!
      stHonestAbs = ledgerStateD frcSameNotFound txBase Nothing False 0 0 (some inp0Data) (some inp0Data) emptyRoot
      (txHonestAbs, rHonestAbs) = mkDirectAbsentTx stHonestAbs

      -- Absent convicts against later phase (OutputNonCanonical, phase 8 > 7)
      stLaterAbs = ledgerStateD frcLaterPhase txBase Nothing False 0 0 (some inp0Data) none emptyRoot
      (txLaterAbs, rLaterAbs) = mkDirectAbsentTx stLaterAbs

      -- Absent refused against earlier phase (FeeBelowMinimum, phase 2 < 7)
      stEarlierAbs = ledgerStateD frcEarlierPhase txBase Nothing False 0 0 (some inp0Data) none emptyRoot
      (txEarlierAbs, rEarlierAbs) = mkDirectAbsentTx stEarlierAbs

      -- NetworkIdMismatch polarity: body_network_mismatch = True (phase 2 -> Reject) vs False (phase 8 -> Accept)
      stNetTrue = ledgerStateD frcNetMismatch txBase Nothing True 0 0 (some inp0Data) none emptyRoot
      (txNetTrue, rNetTrue) = mkDirectAbsentTx stNetTrue
      stNetFalse = ledgerStateD frcNetMismatch txBase Nothing False 0 0 (some inp0Data) none emptyRoot
      (txNetFalse, rNetFalse) = mkDirectAbsentTx stNetFalse

      -- ValidityIntervalExcludesBlockSlot (phase 7, precedes resolution inputs -> Reject)
      stValExcl = ledgerStateD frcValExcl txBase Nothing False 0 0 (some inp0Data) none emptyRoot
      (txValExcl, rValExcl) = mkDirectAbsentTx stValExcl

      -- Same input, later subcheck (SpendInputSignerMissing subcheck 5 > InputNotFound subcheck 0 -> Accept)
      stLaterSub = ledgerStateD frcSpendSigner txBase Nothing False 0 0 (some inp0Data) (some inp0Data) emptyRoot
      (txLaterSub, rLaterSub) = mkDirectAbsentTx stLaterSub

      -- Later out-ref claimed (inp1 > inp0 -> Accept); earlier out-ref claimed (inp0 < inp1 -> Reject)
      stClaimLater = ledgerStateD frcOtherIdxNotFound txBase Nothing False 0 0 (some inp0Data) (some inp1Data) emptyRoot
      (txClaimLater, rClaimLater) = mkDirectAbsentTx stClaimLater
      stClaimEarlier = ledgerStateD frcSameNotFound txBase Nothing False 0 1 (some inp1Data) (some inp0Data) emptyRoot
      (txClaimEarlier, rClaimEarlier) =
        let base = finalizeBaseTx name (some stClaimEarlier) []
            k1 = inputItem inp1TxId 1
            tx =
              base
                { withdrawals = [(ScriptCredential (ScriptHash (toBuiltin preprodTesting.pexcludesValidatorHash)), 0)]
                , redeemers = (pexcludesPurposeL, List [B emptyRoot, B k1, List []]) : base.redeemers
                }
         in (tx, mkRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)) evAbsentDirect)

      -- Out-of-domain claimed input (claimed_input = None -> Accept)
      stClaimOod = ledgerStateD frcOtherIdxNotFound txBase Nothing False 0 0 (some inp0Data) none emptyRoot
      (txClaimOod, rClaimOod) = mkDirectAbsentTx stClaimOod

      -- Present evidence
      stPresConvict = ledgerStateD frcSameNotFound txBase Nothing False 0 0 (some inp0Data) (some inp0Data) presentRoot
      (txPresConvict, rPresConvict) = mkPlainTx stPresConvict (evPresent valHash)
      (txPresBadVh, rPresBadVh) = mkPlainTx stPresConvict (evPresent (blake "\x00"))
      stPresAcc = ledgerStateD accSubj txBase (Just 0) False 0 0 (some inp0Data) none presentRoot
      (txPresAcc, rPresAcc) = mkPlainTx stPresAcc (evPresent valHash)
      stPresOtherIdx = ledgerStateD frcOtherIdxNotFound txBase Nothing False 0 0 (some inp0Data) (some inp1Data) presentRoot
      (txPresOtherIdx, rPresOtherIdx) = mkPlainTx stPresOtherIdx (evPresent valHash)
      stPresOtherField = ledgerStateD frcOtherFieldNotFound txBase Nothing False 0 0 (some inp0Data) (some ref0Data) presentRoot
      (txPresOtherField, rPresOtherField) = mkPlainTx stPresOtherField (evPresent valHash)

      -- OutOfDomain evidence
      stOodConvict = ledgerStateD frcSameNotFound txBase Nothing False 0 0 none none emptyRoot
      (txOodConvict, rOodConvict) = mkPlainTx stOodConvict evOutOfDomain
      stOodAcc = ledgerStateD accSubj txBase (Just 0) False 0 0 none none emptyRoot
      (txOodAcc, rOodAcc) = mkPlainTx stOodAcc evOutOfDomain
      (txOodWithInput, rOodWithInput) = mkPlainTx stPresConvict evOutOfDomain
   in [ spend (step04Params roles) "Absent: accepted direct pexcludes" Accept txAccDir rAccDir
      , spend (step04Params roles) "Absent: accepted published-chunk" Accept txAccChk rAccChk
      , spend (step04Params roles) "Absent: forced valid leaf" Accept txFrcValidAbs rFrcValidAbs
      , spend (step04Params roles) "Absent: honest rejection same InputNotFound refused" Reject txHonestAbs rHonestAbs
      , spend (step04Params roles) "Absent: later phase OutputNonCanonical convicts" Accept txLaterAbs rLaterAbs
      , spend (step04Params roles) "Absent: earlier phase FeeBelowMinimum refused" Reject txEarlierAbs rEarlierAbs
      , spend (step04Params roles) "Absent: NetworkIdMismatch with body mismatch refused" Reject txNetTrue rNetTrue
      , spend (step04Params roles) "Absent: NetworkIdMismatch without body mismatch convicts" Accept txNetFalse rNetFalse
      , spend (step04Params roles) "Absent: ValidityIntervalExcludesBlockSlot refused" Reject txValExcl rValExcl
      , spend (step04Params roles) "Absent: same input later subcheck SpendInputSignerMissing convicts" Accept txLaterSub rLaterSub
      , spend (step04Params roles) "Absent: later claimed out-ref convicts" Accept txClaimLater rClaimLater
      , spend (step04Params roles) "Absent: earlier claimed out-ref refused" Reject txClaimEarlier rClaimEarlier
      , spend (step04Params roles) "Absent: out-of-domain claimed input convicts" Accept txClaimOod rClaimOod
      , spend (step04Params roles) "Present: forced rejection of present input convicts" Accept txPresConvict rPresConvict
      , spend (step04Params roles) "Present: wrong value_hash rejected" Reject txPresBadVh rPresBadVh
      , spend (step04Params roles) "Present: honest accepted input refused" Reject txPresAcc rPresAcc
      , spend (step04Params roles) "Present: rejection naming another index refused" Reject txPresOtherIdx rPresOtherIdx
      , spend (step04Params roles) "Present: rejection naming another field refused" Reject txPresOtherField rPresOtherField
      , spend (step04Params roles) "OutOfDomain: forced rejection with selected_input None convicts" Accept txOodConvict rOodConvict
      , spend (step04Params roles) "OutOfDomain: accepted subject refused" Reject txOodAcc rOodAcc
      , spend (step04Params roles) "OutOfDomain: selected_input Some rejected" Reject txOodWithInput rOodWithInput
      ]
        <> finalizeChecks (step04Params roles) name (some stOodConvict) [] (\i o m -> mkRed i o m evOutOfDomain)
        <> cancelCases (\thread -> step04Params roles {threadPolicy = thread}) name (some stOodConvict)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "input_existence"
    [ differentialPort
        ledger
        "fraud_proofs/no_input/step_01.main.spend"
        step01Cases
    , differentialPort
        ledger
        "fraud_proofs/no_input/step_01.main.else"
        (purposeCases (step1Params threadCs))
    , differentialPort
        ledger
        "fraud_proofs/no_input/step_02.main.spend"
        (step02Cases 0)
    , differentialPort
        ledger
        "fraud_proofs/no_input/step_02.main.else"
        (purposeCases (step02Params threadCs))
    , differentialPort
        ledger
        "fraud_proofs/no_input/step_03.main.spend"
        step03Cases
    , differentialPort
        ledger
        "fraud_proofs/no_input/step_03.main.else"
        (purposeCases (step03Params threadCs))
    , differentialPort
        ledger
        "fraud_proofs/no_input/step_04.main.spend"
        step04Cases
    , differentialPort
        ledger
        "fraud_proofs/no_input/step_04.main.else"
        (purposeCases (step04Params roles))
    , differentialPort
        ledger
        "fraud_proofs/no_reference_input/step_01.main.spend"
        step01Cases
    , differentialPort
        ledger
        "fraud_proofs/no_reference_input/step_01.main.else"
        (purposeCases (step1Params threadCs))
    , differentialPort
        ledger
        "fraud_proofs/no_reference_input/step_02.main.spend"
        (step02Cases 1)
    , differentialPort
        ledger
        "fraud_proofs/no_reference_input/step_02.main.else"
        (purposeCases (step02Params threadCs))
    , differentialPort
        ledger
        "fraud_proofs/no_reference_input/step_03.main.spend"
        step03Cases
    , differentialPort
        ledger
        "fraud_proofs/no_reference_input/step_03.main.else"
        (purposeCases (step03Params threadCs))
    , differentialPort
        ledger
        "fraud_proofs/no_reference_input/step_04.main.spend"
        step04Cases
    , differentialPort
        ledger
        "fraud_proofs/no_reference_input/step_04.main.else"
        (purposeCases (step04Params roles))
    ]
