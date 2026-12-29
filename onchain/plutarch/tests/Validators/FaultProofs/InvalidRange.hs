{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for the @invalid_range@ fault-proof family (P020:
@step_01@ and @step_02@) against the Aiken build.
-}
module Validators.FaultProofs.InvalidRange (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx (Tx (..))
import Validators.FaultProofs.StepCases (Closing (..), Roles (..), bytes, cancelCases, continueCases, finalizeCases, none, purposeCases, roles, some)
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 6]

malformedReason, excludesReason, otherReason, netMismatchReason, phase4Reason, phase6Reason, inputAbsentReason, phase12Reason :: Data
malformedReason = Constr 4 []
excludesReason = Constr 17 []
otherReason = Constr 2 []
netMismatchReason = Constr 5 []
phase4Reason = Constr 7 [I 0]
phase6Reason = Constr 16 [I 0]
inputAbsentReason = Constr 18 [I 0, I 0]
phase12Reason = Constr 46 []

-- NormalizedTimeRange constructors
closedR :: Integer -> Integer -> Data
closedR lo hi = Constr 0 [I lo, I hi]

fromNegInfR, toPosInfR :: Integer -> Data
fromNegInfR hi = Constr 1 [I hi]
toPosInfR lo = Constr 2 [I lo]

alwaysR, invalidR :: Data
alwaysR = Constr 3 []
invalidR = Constr 4 []

state2 :: Data -> Integer -> Data -> Data
state2 subject slot range = Constr 0 [subject, I slot, range]

txAlways, txFromNeg, txToPos, txClosed, txEmpty, txInverted, txBadCode, txNet1Closed :: TxFixture
txAlways = mkTxFixture baseBody {bStart = -1, bEnd = -1}
txFromNeg = mkTxFixture baseBody {bStart = -1, bEnd = 10}
txToPos = mkTxFixture baseBody {bStart = 10, bEnd = -1}
txClosed = mkTxFixture baseBody {bStart = 10, bEnd = 11}
txEmpty = mkTxFixture baseBody {bStart = 10, bEnd = 10}
txInverted = mkTxFixture baseBody {bStart = 9, bEnd = 5}
txBadCode = mkTxFixture baseBody {bStart = 5, bEnd = 9, bValidityCode = 1}
txNet1Closed = mkTxFixture baseBody {bStart = 10, bEnd = 11, bNetworkId = 1}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7c

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x72), I 11]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

rangeParams :: CurrencySymbol -> [Data]
rangeParams policy = step1Params policy <> [B protocolPolicy]

withSlotConfig :: Tx -> Tx
withSlotConfig tx = tx {referenceInputs = tx.referenceInputs <> [protocolRefWithSlots 1 2 (Constr 0 [I 1_699_999_999_001, I 42, I 1_000])]}

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0
      contRed s = Constr 1 [Constr 0 [s]]
      accCase label tf range =
        let (tx, incl) = acceptedBlockTx cat4 hdrAcc tf txPhasRoot none (state2 (acceptedSubject tf.tfTxId) 42 range)
         in spend (rangeParams threadCs) label Accept (withSlotConfig tx) (contRed (acceptedSourceArg incl))
      (txDirect, _) = acceptedBlockTx cat4 hdrAcc txClosed txPhasRoot none (state2 (acceptedSubject txClosed.tfTxId) 42 (closedR 10 10))
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txClosed txPhasRoot none (state2 (acceptedSubject txClosed.tfTxId) 42 (closedR 10 10))
      (txPriorSome, inclPriorSome) = acceptedBlockTx cat4 hdrAcc txClosed txPhasRoot (some (I 0)) (state2 (acceptedSubject txClosed.tfTxId) 42 (closedR 10 10))
      (txInvCode, inclInvCode) = acceptedBlockTx cat4 hdrAcc txBadCode txPhasRoot none (state2 (acceptedSubject txBadCode.tfTxId) 42 (closedR 5 8))
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txInverted Nothing)
      (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txClosed (Just excludesReason))
      (fRootBodyNet, fMemBodyNet) = forcedMembership forcedKey (forcedLeaf txNet1Closed (Just netMismatchReason))
      (fRootOutNet, fMemOutNet) = forcedMembership forcedKey (forcedLeaf txClosed (Just netMismatchReason))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1
      hdrFR = headerDataFor emptyRoot 0 fRootR 1
      hdrFBodyNet = headerDataFor emptyRoot 0 fRootBodyNet 1
      hdrFOutNet = headerDataFor emptyRoot 0 fRootOutNet 1
      (txFV, srcFV) = timedForcedContinueTx cat4 hdrFV fMemV none (state2 (forcedSubject txInverted.tfTxId forcedKeyBytes Nothing) 42 invalidR)
      (txFR, srcFR) = timedForcedContinueTx cat4 hdrFR fMemR none (state2 (forcedSubject txClosed.tfTxId forcedKeyBytes (Just excludesReason)) 42 (closedR 10 10))
      (txFBodyNet, srcFBodyNet) = timedForcedContinueTx cat4 hdrFBodyNet fMemBodyNet none (state2 (forcedSubject txNet1Closed.tfTxId forcedKeyBytes (Just netMismatchReason)) 42 (closedR 10 10))
      (txFOutNet, srcFOutNet) = timedForcedContinueTx cat4 hdrFOutNet fMemOutNet none (state2 (forcedSubject txClosed.tfTxId forcedKeyBytes (Just netMismatchReason)) 42 (closedR 10 10))
      (txFPriorSome, srcFPriorSome) = timedForcedContinueTx cat4 hdrFV fMemV (some (I 0)) (state2 (forcedSubject txInverted.tfTxId forcedKeyBytes Nothing) 42 invalidR)
      nameAcc = threadNameFor cat4 hdrAcc
      continueSkeleton =
        continueCases "continue" (rangeParams threadCs) threadCs nameAcc (withSlotConfig txDirect) (acceptedContinueRed txClosed txPhasRoot contRed)
   in [ accCase "AcceptedSource: Always (-1,-1)" txAlways alwaysR
      , accCase "AcceptedSource: FromNegInf (-1,10 -> upper 9)" txFromNeg (fromNegInfR 9)
      , accCase "AcceptedSource: ToPosInf (10,-1)" txToPos (toPosInfR 10)
      , accCase "AcceptedSource: ClosedRange (10,11 -> [10,10])" txClosed (closedR 10 10)
      , accCase "AcceptedSource: InvalidRange empty (10,10)" txEmpty invalidR
      , accCase "AcceptedSource: InvalidRange inverted (9,5)" txInverted invalidR
      , spend (rangeParams threadCs) "missing parameters" Reject txChunk (contRed (acceptedSourceArg inclChunk))
      , spend (rangeParams threadCs) "wrong forced block" Reject (withSlotConfig txFV {referenceInputs = [hubRefIn, blockRefIn hdrFR]}) (contRed srcFV)
      , spend (rangeParams threadCs) "AcceptedSource: published-chunk" Accept (withSlotConfig txChunk) (contRed (acceptedSourceArg inclChunk))
      , spend (rangeParams threadCs) "AcceptedSource: prior Some state rejected" Reject (withSlotConfig txPriorSome) (contRed (acceptedSourceArg inclPriorSome))
      , spend (rangeParams threadCs) "AcceptedSource: validity_code 1 rejected" Reject (withSlotConfig txInvCode) (contRed (acceptedSourceArg inclInvCode))
      , spend (rangeParams threadCs) "ForcedSource: valid leaf inverted range" Accept (withSlotConfig txFV) (contRed srcFV)
      , spend (rangeParams threadCs) "ForcedSource: rejected leaf closed range" Accept (withSlotConfig txFR) (contRed srcFR)
      , spend (rangeParams threadCs) "ForcedSource: Phase 2 body NetworkIdMismatch rejected" Reject (withSlotConfig txFBodyNet) (contRed srcFBodyNet)
      , spend (rangeParams threadCs) "ForcedSource: Phase 8 output NetworkIdMismatch accepted" Accept (withSlotConfig txFOutNet) (contRed srcFOutNet)
      , spend (rangeParams threadCs) "ForcedSource: prior Some state rejected" Reject (withSlotConfig txFPriorSome) (contRed srcFPriorSome)
      ]
        <> cancelCases rangeParams nameAcc none
        <> continueSkeleton

blueprintOrder3 :: Roles -> [Data]
blueprintOrder3 r = [B (symbolBytes r.proofPolicy), toData (r.proofAddress :: Address), B (symbolBytes r.threadPolicy)]

step02Closing :: Closing
step02Closing =
  let tid = bytes 32 0xd2
      accSub = acceptedSubject tid
      forMal = forcedSubject tid "\x81" (Just malformedReason)
      forExc = forcedSubject tid "\x81" (Just excludesReason)
      forOther = forcedSubject tid "\x81" (Just otherReason)
      forPhase4 = forcedSubject tid "\x81" (Just phase4Reason)
      forPhase6 = forcedSubject tid "\x81" (Just phase6Reason)
      forInputAbsent = forcedSubject tid "\x81" (Just inputAbsentReason)
      forPhase8Net = forcedSubject tid "\x81" (Just netMismatchReason)
      forPhase12 = forcedSubject tid "\x81" (Just phase12Reason)
      badSub = Constr 0 [I 1, I 0, I 0, bytes 31 0xd2 `seq` B (bytes 31 0xd2), B "", none]
   in Closing
        { parameters = blueprintOrder3
        , threadName = BS.pack cat4 <> hash28 0x5a
        , established =
            [ ("accepted: ClosedRange upper < slot", state2 accSub 10 (closedR 5 8))
            , ("accepted: ClosedRange lower > slot", state2 accSub 10 (closedR 11 20))
            , ("accepted: FromNegInf upper < slot", state2 accSub 10 (fromNegInfR 9))
            , ("accepted: ToPosInf lower > slot", state2 accSub 10 (toPosInfR 11))
            , ("accepted: InvalidRange", state2 accSub 10 invalidR)
            , ("forced Malformed: valid ClosedRange [10,10] contradicts", state2 forMal 10 (closedR 10 10))
            , ("forced Malformed: slot-excluding ClosedRange [5,8] still contradicts Malformed", state2 forMal 10 (closedR 5 8))
            , ("forced Malformed: Always contradicts", state2 forMal 10 alwaysR)
            , ("forced ExcludesSlot: ClosedRange [10,10] containing slot contradicts", state2 forExc 10 (closedR 10 10))
            , ("forced ExcludesSlot: FromNegInf 10 containing slot contradicts", state2 forExc 10 (fromNegInfR 10))
            , ("forced ExcludesSlot: ToPosInf 10 containing slot contradicts", state2 forExc 10 (toPosInfR 10))
            , ("forced ExcludesSlot: Always contradicts", state2 forExc 10 alwaysR)
            , ("forced ExcludesSlot: InvalidRange contradicts ExcludesSlot", state2 forExc 10 invalidR)
            , ("compound: Malformed precedes Phase 4", state2 forPhase4 10 invalidR)
            , ("compound: Malformed precedes Phase 12", state2 forPhase12 10 invalidR)
            , ("compound: ExcludesSlot precedes Phase 7 InputAbsent (tag 18)", state2 forInputAbsent 10 (closedR 5 8))
            , ("compound: ExcludesSlot precedes Phase 8 output NetworkIdMismatch", state2 forPhase8Net 10 (closedR 5 8))
            , ("compound: ExcludesSlot precedes Phase 12 ValueNotPreserved", state2 forPhase12 10 (closedR 5 8))
            ]
        , refused =
            [ ("accepted: ClosedRange [10,10] at slot 10", state2 accSub 10 (closedR 10 10))
            , ("accepted: FromNegInf 10 at slot 10", state2 accSub 10 (fromNegInfR 10))
            , ("accepted: ToPosInf 10 at slot 10", state2 accSub 10 (toPosInfR 10))
            , ("accepted: Always at slot 10", state2 accSub 10 alwaysR)
            , ("forced Malformed: InvalidRange genuine", state2 forMal 10 invalidR)
            , ("forced ExcludesSlot: ClosedRange [5,8] genuine", state2 forExc 10 (closedR 5 8))
            , ("forced ExcludesSlot: ClosedRange [11,20] genuine", state2 forExc 10 (closedR 11 20))
            , ("forced ExcludesSlot: FromNegInf 9 genuine", state2 forExc 10 (fromNegInfR 9))
            , ("forced ExcludesSlot: ToPosInf 11 genuine", state2 forExc 10 (toPosInfR 11))
            , ("forced wrong reason (EmptyInputs)", state2 forOther 10 alwaysR)
            , ("compound: Phase 3 EmptyInputs precedes Malformed", state2 forOther 10 invalidR)
            , ("compound: Phase 6 precedes ExcludesSlot", state2 forPhase6 10 (closedR 5 8))
            , ("compound: Phase 12 with valid range does not convict", state2 forPhase12 10 (closedR 10 10))
            , ("compound: Phase 7 InputAbsent with valid range does not convict", state2 forInputAbsent 10 (closedR 10 10))
            , ("non-canonical subject", state2 badSub 10 invalidR)
            , ("invalid NormalizedTimeRange tag 5", state2 accSub 10 (Constr 5 []))
            ]
        }

step02Cases :: [Case]
step02Cases =
  cancelCases (\thread -> step02Closing.parameters roles {threadPolicy = thread}) step02Closing.threadName (some (snd (head step02Closing.established)))
    <> finalizeCases step02Closing

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "invalid_range"
    [ differentialPort ledger "fraud_proofs/invalid_range/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/invalid_range/step_01.main.else" (purposeCases (rangeParams threadCs))
    , differentialPort ledger "fraud_proofs/invalid_range/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/invalid_range/step_02.main.else" (purposeCases (step02Closing.parameters roles))
    ]
