{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for the @min_fee@ fault-proof family (P024:
@step_01@ and @step_02@) against the Aiken build.
-}
module Validators.FaultProofs.MinFee (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Word (Word8)
import Kernels.NativeTxSupport (blake)
import Midgard.Lib.NativeTx.FieldAccess (fieldPreimageCertificateAssetName)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated, preprodScripts, units)
import Testing.Tx
import Validators.FaultProofs.StepCases (Roles (..), bytes, cancelCases, continueCases, inline, none, purposeCases, refAt, roles, some, stepDatum)
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 8]

feeReason, wrongReason, phase0Reason, phase12Reason :: Data
feeReason = Constr 6 []
wrongReason = Constr 5 []
phase0Reason = Constr 0 [I 0]
phase12Reason = Constr 46 []

txFee, txFeeNet1 :: TxFixture
txFee = mkTxFixture baseBody {bFee = 200_000}
txFeeNet1 = mkTxFixture baseBody {bFee = 200_000, bNetworkId = 1}

defBytesEncodedSize :: Integer -> Integer
defBytesEncodedSize n
  | n < 24 = n + 1
  | n <= 255 = n + 2
  | n <= 65_535 = n + 3
  | otherwise = n + 5

intCborLen :: Integer -> Integer
intCborLen n =
  let m = if n < 0 then (-1) - n else n
   in if m < 24 then 1 else if m < 256 then 2 else if m < 65_536 then 3 else if m < 4_294_967_296 then 5 else 9

canonicalSize :: TxFixture -> Integer
canonicalSize tf =
  73
    + sum (defBytesEncodedSize . toInteger . BS.length <$> tf.tfFields)
    + intCborLen tf.tfSpec.bFee
    + intCborLen tf.tfSpec.bStart
    + intCborLen tf.tfSpec.bEnd
    + intCborLen tf.tfSpec.bNetworkId

-- With minFeeA = 44 and exactFeeB = fee - 44 * size, minFee == fee exactly.
minFeeA, exactFeeB :: Integer
minFeeA = 44
exactFeeB = txFee.tfSpec.bFee - minFeeA * canonicalSize txFee

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7f

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x75), I 19]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

state2 :: Data -> TxFixture -> ByteString -> Integer -> Integer -> Data
state2 subject tf tid a b = Constr 0 [subject, tf.tfForcedCompactData, B tid, I a, I b]

feeParams :: CurrencySymbol -> [Data]
feeParams policy = step1Params policy <> [B protocolPolicy]

step01Cases :: [Case]
step01Cases =
  let withFees b tx = tx {referenceInputs = tx.referenceInputs <> [protocolRef minFeeA b]}
      hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10
      accSt = state2 (acceptedSubject txFee.tfTxId) txFee txFee.tfTxId minFeeA (exactFeeB + 1)
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc txFee txPhasRoot none accSt
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txFee txPhasRoot none accSt
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txFee Nothing)
      (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txFee (Just feeReason))
      (fRootWR, fMemWR) = forcedMembership forcedKey (forcedLeaf txFee (Just wrongReason))
      (fRootP12, fMemP12) = forcedMembership forcedKey (forcedLeaf txFee (Just phase12Reason))
      (fRootP0, fMemP0) = forcedMembership forcedKey (forcedLeaf txFee (Just phase0Reason))
      (fRootBodyNet, fMemBodyNet) = forcedMembership forcedKey (forcedLeaf txFeeNet1 (Just wrongReason))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10
      hdrFR = headerDataFor emptyRoot 0 fRootR 1 10
      hdrFWR = headerDataFor emptyRoot 0 fRootWR 1 10
      hdrFP12 = headerDataFor emptyRoot 0 fRootP12 1 10
      hdrFP0 = headerDataFor emptyRoot 0 fRootP0 1 10
      hdrFBodyNet = headerDataFor emptyRoot 0 fRootBodyNet 1 10
      (txFV, srcFV) = forcedContinueTx cat4 hdrFV fMemV none (state2 (forcedSubject txFee.tfTxId forcedKeyBytes Nothing) txFee txFee.tfTxId minFeeA (exactFeeB + 1))
      (txFR, srcFR) = forcedContinueTx cat4 hdrFR fMemR none (state2 (forcedSubject txFee.tfTxId forcedKeyBytes (Just feeReason)) txFee txFee.tfTxId minFeeA exactFeeB)
      (txFWR, srcFWR) = forcedContinueTx cat4 hdrFWR fMemWR none (state2 (forcedSubject txFee.tfTxId forcedKeyBytes (Just wrongReason)) txFee txFee.tfTxId minFeeA (exactFeeB + 1))
      (txFP12, srcFP12) = forcedContinueTx cat4 hdrFP12 fMemP12 none (state2 (forcedSubject txFee.tfTxId forcedKeyBytes (Just phase12Reason)) txFee txFee.tfTxId minFeeA (exactFeeB + 1))
      (txFP0, srcFP0) = forcedContinueTx cat4 hdrFP0 fMemP0 none (state2 (forcedSubject txFee.tfTxId forcedKeyBytes (Just phase0Reason)) txFee txFee.tfTxId minFeeA (exactFeeB + 1))
      (txFBodyNet, srcFBodyNet) = forcedContinueTx cat4 hdrFBodyNet fMemBodyNet none (state2 (forcedSubject txFeeNet1.tfTxId forcedKeyBytes (Just wrongReason)) txFeeNet1 txFeeNet1.tfTxId minFeeA (exactFeeB + 1))
      contRed s = Constr 1 [Constr 0 [s]]
      nameAcc = threadNameFor cat4 hdrAcc
      txWrongFeeB = txDirect {outputs = [nextOut nextHash nameAcc (stepDatum (some (state2 (acceptedSubject txFee.tfTxId) txFee txFee.tfTxId minFeeA exactFeeB)))]}
      continueSkeleton =
        continueCases "continue" (feeParams threadCs) threadCs nameAcc (withFees (exactFeeB + 1) txDirect) (acceptedContinueRed txFee txPhasRoot contRed)
   in [ spend (feeParams threadCs) "AcceptedSource: direct phas" Accept (withFees (exactFeeB + 1) txDirect) (contRed (acceptedSourceArg inclDirect))
      , spend (feeParams threadCs) "missing fee reference" Reject txDirect (contRed (acceptedSourceArg inclDirect))
      , spend (feeParams threadCs) "same header with changed fees" Accept (withFees exactFeeB txWrongFeeB) (contRed (acceptedSourceArg inclDirect))
      , spend (feeParams threadCs) "AcceptedSource: published-chunk" Accept (withFees (exactFeeB + 1) txChunk) (contRed (acceptedSourceArg inclChunk))
      , spend (feeParams threadCs) "AcceptedSource: mismatched min_fee_b rejected" Reject (withFees (exactFeeB + 1) txWrongFeeB) (contRed (acceptedSourceArg inclDirect))
      , spend (feeParams threadCs) "ForcedSource: valid leaf" Accept (withFees (exactFeeB + 1) txFV) (contRed srcFV)
      , spend (feeParams threadCs) "ForcedSource: rejected leaf with FeeBelowMinimum" Accept (withFees exactFeeB txFR) (contRed srcFR)
      , spend (feeParams threadCs) "ForcedSource: compound fault Phase 8 output NetworkIdMismatch accepted" Accept (withFees (exactFeeB + 1) txFWR) (contRed srcFWR)
      , spend (feeParams threadCs) "ForcedSource: compound fault Phase 12 ValueNotPreserved accepted" Accept (withFees (exactFeeB + 1) txFP12) (contRed srcFP12)
      , spend (feeParams threadCs) "ForcedSource: Phase 0 FieldPreimageLengthMismatch rejected" Reject (withFees (exactFeeB + 1) txFP0) (contRed srcFP0)
      , spend (feeParams threadCs) "ForcedSource: Phase 2 body NetworkIdMismatch rejected" Reject (withFees (exactFeeB + 1) txFBodyNet) (contRed srcFBodyNet)
      ]
        <> cancelCases feeParams nameAcc none
        <> continueSkeleton

-- | Build a 9-fields-at-32-KB-simultaneously Tier-3 certified @min_fee/step_02@
-- test case (zero chunk reference inputs, O(1) certificate total read).
tier3NineBy32KbCase :: Case
tier3NineBy32KbCase =
  let name = BS.pack cat4 <> hash28 0x5b
      params = step2FinalParams roles
      hs = [bytes 32 (0x10 + fromIntegral i) | i <- [0 .. 8 :: Int]]
      bodyCbor =
        "\x8c"
          <> h32 (hs !! 0)
          <> h32 (hs !! 1)
          <> h32 (hs !! 2)
          <> "\x1a\x00\x03\x0d\x40" -- fee = 200_000
          <> "\x20" -- start = -1
          <> "\x20" -- end = -1
          <> h32 (hs !! 3)
          <> h32 (hs !! 4)
          <> h32 (hs !! 5)
          <> h32 emptySih
          <> h32 (bytes 32 0x00)
          <> "\x00" -- network_id = 0
      bodyData =
        Constr
          0
          [ B (hs !! 0)
          , B (hs !! 1)
          , B (hs !! 2)
          , I 200_000
          , I (-1)
          , I (-1)
          , B (hs !! 3)
          , B (hs !! 4)
          , B (hs !! 5)
          , B emptySih
          , B (bytes 32 0x00)
          , I 0
          ]
      tid = blake ("MidgardNativeTxBodyV1\x01" <> bodyCbor)
      wsCbor = "\x83" <> h32 (hs !! 7) <> h32 (hs !! 6) <> h32 (hs !! 8)
      wsData = Constr 0 [B (hs !! 7), B (hs !! 6), B (hs !! 8)]
      wsHash = blake wsCbor
      compactNormal = "\x84\x01" <> bodyCbor <> h32 wsHash <> "\x00"
      st = Constr 0 [acceptedSubject tid, Constr 0 [bodyData, B wsHash], B tid, I minFeeA, I 155_381]
      certRefFor i = refAt (0x70 + fromIntegral i) 0
      certIn i =
        TxInInfo (certRefFor i) $
          TxOut
            (scriptAddress fpPolicy)
            (value 2_000_000 [(cs fpPolicy, tn fieldPreimageCertificateAssetName, 1)])
            ( inline $
                Constr
                  0
                  [ B (bytes 28 0xab)
                  , B tid
                  , I (toInteger i)
                  , B (hs !! i)
                  , I 32_768
                  , List [B (bytes 32 0xaa), B (bytes 32 0xbb), B (bytes 32 0xcc)]
                  ]
            )
            Nothing
      tx = finalizeBaseTx name (some st) (certIn <$> [0 .. 8 :: Int])
      cars = [Constr 2 [I (refAtIdx tx (certRefFor i)), List []] | i <- [0 .. 8 :: Int]]
      red =
        Constr
          1
          [ Constr
              0
              [ I (inputAt tx)
              , I (outputAtAddr roles.proofAddress tx)
              , I (redeemerAt tx (Minting roles.proofPolicy))
              , B compactNormal
              , wsData
              , List cars
              ]
          ]
   in spend params "accepted: 9x32KB Tier-3 certified fields O(1) finalizes" Accept tx red

tier3BudgetTest :: TestTree
tier3BudgetTest =
  testCase "step_02 9x32KB Tier-3 ExUnits (< 1_000_000_000 CPU, < 3_000_000 MEM)" $ do
    let c = tier3NineBy32KbCase
        script = preprodScripts Map.! "fraud_proofs/min_fee/step_02.main.spend"
        (res, ExBudget cpu mem) = evaluated script (c.params <> [toData c.scriptContext])
        cpuU = units cpu
        memU = units mem
    assertBool "expected 9x32KB Tier-3 case to accept" $ case res of
      Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> True
      _ -> False
    assertBool ("CPU " <> show cpuU <> " >= 1_000_000_000") (cpuU < 1_000_000_000)
    assertBool ("MEM " <> show memU <> " >= 3_000_000") (memU < 3_000_000)

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x5a
      params = step2FinalParams roles
      inlineCarriages tf = [Constr 0 [B f] | f <- tf.tfFields]
      mkRed inIdx outIdx proofIdx compact wsData carriages =
        Constr 1 [Constr 0 [I inIdx, I outIdx, I proofIdx, B compact, wsData, List carriages]]
      run label expect st refs compact wsData carriages =
        let tx = finalizeBaseTx name (some st) refs
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)) compact wsData carriages)
      accSt b = state2 (acceptedSubject txFee.tfTxId) txFee txFee.tfTxId minFeeA b
      forSt r b = state2 (forcedSubject txFee.tfTxId forcedKeyBytes (Just r)) txFee txFee.tfTxId minFeeA b
      cars = inlineCarriages txFee
      -- Tier-2 ref-input carriage on field 0
      rawOut0 = TxInInfo rawRef (TxOut (scriptAddress ownScript) (adaValue 2_000_000) (inline (B (txFee.tfFields !! 0))) Nothing)
      carsWithRef0 = Constr 1 [I 0] : tail cars
      forgedWsData = Constr 0 [B (bytes 32 0x99), B (bytes 32 0x99), B (bytes 32 0x99)]
      txOtherWs = mkTxFixture baseBody {bFee = 200_000, bAddrWits = [witnessItem otherVkey badSig]}
   in [ run "accepted: fee 1 below minimum finalizes" Accept (accSt (exactFeeB + 1)) [] txFee.tfCompactNormal txFee.tfWitnessSetData cars
      , run "accepted: tier-2 ref-input on field 0 finalizes" Accept (accSt (exactFeeB + 1)) [rawOut0] txFee.tfCompactNormal txFee.tfWitnessSetData carsWithRef0
      , tier3NineBy32KbCase
      , run "accepted: fee exactly at minimum rejected" Reject (accSt exactFeeB) [] txFee.tfCompactNormal txFee.tfWitnessSetData cars
      , run "accepted: fee 1 above minimum rejected" Reject (accSt (exactFeeB - 1)) [] txFee.tfCompactNormal txFee.tfWitnessSetData cars
      , run "accepted: 8 carriages (too few) rejected" Reject (accSt (exactFeeB + 1)) [] txFee.tfCompactNormal txFee.tfWitnessSetData (take 8 cars)
      , run "accepted: 10 carriages (too many) rejected" Reject (accSt (exactFeeB + 1)) [] txFee.tfCompactNormal txFee.tfWitnessSetData (cars <> [Constr 0 [B "\x80"]])
      , run "accepted: forged witness_set rejected" Reject (accSt (exactFeeB + 1)) [] txFee.tfCompactNormal forgedWsData cars
      , run "accepted: forged compact witness_set_hash rejected" Reject (accSt (exactFeeB + 1)) [] txOtherWs.tfCompactNormal txOtherWs.tfWitnessSetData (inlineCarriages txOtherWs)
      , run "accepted: bad_tx_id /= subject.transaction_id rejected" Reject (state2 (acceptedSubject txFee.tfTxId) txFee (bytes 32 0xee) minFeeA (exactFeeB + 1)) [] txFee.tfCompactNormal txFee.tfWitnessSetData cars
      , run "forced rejection: fee exactly at minimum contradicts and finalizes" Accept (forSt feeReason exactFeeB) [] txFee.tfCompactForced txFee.tfWitnessSetData cars
      , run "forced rejection: fee 1 above minimum contradicts and finalizes" Accept (forSt feeReason (exactFeeB - 1)) [] txFee.tfCompactForced txFee.tfWitnessSetData cars
      , run "forced rejection: fee 1 below minimum rejected" Reject (forSt feeReason (exactFeeB + 1)) [] txFee.tfCompactForced txFee.tfWitnessSetData cars
      , run "forced rejection: wrong rejection reason rejected when fee meets min" Reject (forSt wrongReason exactFeeB) [] txFee.tfCompactForced txFee.tfWitnessSetData cars
      , run "forced rejection: compound fault Phase 12 with fee below min convicts" Accept (forSt phase12Reason (exactFeeB + 1)) [] txFee.tfCompactForced txFee.tfWitnessSetData cars
      , run "forced rejection: compound fault Phase 8 output NetworkIdMismatch with fee below min convicts" Accept (forSt wrongReason (exactFeeB + 1)) [] txFee.tfCompactForced txFee.tfWitnessSetData cars
      , run "forced rejection: compound fault Phase 12 with fee at min rejected" Reject (forSt phase12Reason exactFeeB) [] txFee.tfCompactForced txFee.tfWitnessSetData cars
      , run "forced rejection: compound fault Phase 0 with fee below min rejected" Reject (forSt phase0Reason (exactFeeB + 1)) [] txFee.tfCompactForced txFee.tfWitnessSetData cars
      ]
        <> finalizeChecks params name (some (accSt (exactFeeB + 1))) [] (\i o p -> mkRed i o p txFee.tfCompactNormal txFee.tfWitnessSetData cars)
        <> cancelCases (\r -> step2FinalParams roles {threadPolicy = r}) name (some (accSt (exactFeeB + 1)))

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "min_fee"
    [ differentialPort ledger "fraud_proofs/min_fee/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/min_fee/step_01.main.else" (purposeCases (feeParams threadCs))
    , differentialPort ledger "fraud_proofs/min_fee/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/min_fee/step_02.main.else" (purposeCases (step2FinalParams roles))
    , tier3BudgetTest
    ]
