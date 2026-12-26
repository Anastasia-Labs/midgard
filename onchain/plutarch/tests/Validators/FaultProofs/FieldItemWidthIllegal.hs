{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @field_item_width_illegal@ (P033: @step_01@ through
@step_03@) against the Aiken build.
-}
module Validators.FaultProofs.FieldItemWidthIllegal (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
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
cat4 = [0, 0, 0, 0x01]

fiwiReason :: Integer -> Integer -> Data
fiwiReason f i = Constr 1 [I f, I i]

lenReason :: Integer -> Data
lenReason f = Constr 0 [I f]

txLegal, txEmptyMint, txOversizedOut, txBadInputOrder, txGoodWitness :: TxFixture
txLegal = mkTxFixture baseBody {bMint = ["\x01"]}
txEmptyMint = mkTxFixture baseBody {bMint = [""]}
txOversizedOut = mkTxFixture baseBody {bOutputs = [bytes 16_385 0xaa]}
txBadInputOrder = mkTxFixture baseBody {bInputs = [inputItem (bytes 32 0x22) 0, inputItem (bytes 32 0x11) 0]}
txGoodWitness = mkTxFixture baseBody

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7e

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x74), I 33]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

txCompactViewData :: TxFixture -> Bool -> Data
txCompactViewData tf isNormal =
  Constr 0 [tf.tfBodyData, B tf.tfWitnessSetHash, if isNormal then some (I 0) else none]

boundCoord :: Data -> Integer -> Integer -> Data -> Data
boundCoord subject f i compact = Constr 0 [subject, I f, I i, compact]

authItem :: Data -> Integer -> Integer -> Data -> Data
authItem subject f i obs = Constr 0 [subject, I f, I i, obs]

obsOutOfDomain :: Data
obsOutOfDomain = Constr 0 []

obsLegality :: Bool -> Data
obsLegality b = Constr 1 [boolD b]

step2Params :: CurrencySymbol -> [Data]
step2Params thread = [B terminalHash, B (symbolBytes thread), B fpPolicy, B grammarPolicy]

step3Params :: CurrencySymbol -> [Data]
step3Params thread = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes thread)]

-- Step 1 ----------------------------------------------------------------------

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      accSt f i = boundCoord (acceptedSubject txEmptyMint.tfTxId) f i (txCompactViewData txEmptyMint True)
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc txEmptyMint txPhasRoot none (accSt 5 0)
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txEmptyMint txPhasRoot none (accSt 5 0)
      (txUnsupAcc, inclUnsupAcc) = acceptedBlockTx cat4 hdrAcc txEmptyMint txPhasRoot none (accSt 6 0)
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txEmptyMint Nothing)
      (fRootUnsup, fMemUnsup) = forcedMembership forcedKey (forcedLeaf txLegal (Just (fiwiReason 6 0)))
      (fRootNeg, fMemNeg) = forcedMembership forcedKey (forcedLeaf txLegal (Just (fiwiReason 2 (-1))))
      (fRootOther, fMemOther) = forcedMembership forcedKey (forcedLeaf txEmptyMint (Just (lenReason 7)))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFUnsup = headerDataFor emptyRoot 0 fRootUnsup 1 10 44 155_381
      hdrFNeg = headerDataFor emptyRoot 0 fRootNeg 1 10 44 155_381
      hdrFOther = headerDataFor emptyRoot 0 fRootOther 1 10 44 155_381
      (txFV, srcFV) = forcedContinueTx cat4 hdrFV fMemV none (boundCoord (forcedSubject txEmptyMint.tfTxId forcedKeyBytes Nothing) 5 0 (txCompactViewData txEmptyMint False))
      (txFUnsup, srcFUnsup) = forcedContinueTx cat4 hdrFUnsup fMemUnsup none (boundCoord (forcedSubject txLegal.tfTxId forcedKeyBytes (Just (fiwiReason 6 0))) 6 0 (txCompactViewData txLegal False))
      (txFNeg, srcFNeg) = forcedContinueTx cat4 hdrFNeg fMemNeg none (boundCoord (forcedSubject txLegal.tfTxId forcedKeyBytes (Just (fiwiReason 2 (-1)))) 2 (-1) (txCompactViewData txLegal False))
      (txFOther, srcFOther) = forcedContinueTx cat4 hdrFOther fMemOther none (boundCoord (forcedSubject txEmptyMint.tfTxId forcedKeyBytes (Just (lenReason 7))) 5 0 (txCompactViewData txEmptyMint False))
      mkRed src f i = Constr 1 [Constr 0 [src, I f, I i]]
      params = step1Params threadCs
      name = threadNameFor cat4 hdrAcc
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          txDirect
          (acceptedContinueRed txEmptyMint txPhasRoot (\s -> mkRed s 5 0))
   in [ spend params "AcceptedSource: direct phas supported (5, 0)" Accept txDirect (mkRed (acceptedSourceArg inclDirect) 5 0)
      , spend params "AcceptedSource: published-chunk supported (5, 0)" Accept txChunk (mkRed (acceptedSourceArg inclChunk) 5 0)
      , spend params "AcceptedSource: unsupported field 6 rejected" Reject txUnsupAcc (mkRed (acceptedSourceArg inclUnsupAcc) 6 0)
      , spend params "ForcedSource: valid leaf supported (5, 0)" Accept txFV (mkRed srcFV 5 0)
      , spend params "ForcedSource: rejected leaf unsupported field 6 matching reason" Accept txFUnsup (mkRed srcFUnsup 6 0)
      , spend params "ForcedSource: rejected leaf negative item -1 matching reason" Accept txFNeg (mkRed srcFNeg 2 (-1))
      , spend params "ForcedSource: rejected leaf observed earlier supported coordinate (5, 0)" Accept txFOther (mkRed srcFOther 5 0)
      , spend params "ForcedSource: unsupported coordinate not matching reason rejected" Reject txFUnsup (mkRed srcFUnsup 8 0)
      ]
        <> cancelCases step1Params name none
        <> continueSkeleton

-- Step 2 ----------------------------------------------------------------------

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x35
      params = step2Params threadCs
      accMint = acceptedSubject txEmptyMint.tfTxId
      accOut = acceptedSubject txOversizedOut.tfTxId
      accOrd = acceptedSubject txBadInputOrder.tfTxId
      forWit = forcedSubject txGoodWitness.tfTxId forcedKeyBytes (Just (fiwiReason 7 0))
      forUnsup = forcedSubject txLegal.tfTxId forcedKeyBytes (Just (fiwiReason 6 0))
      forOod = forcedSubject txLegal.tfTxId forcedKeyBytes (Just (fiwiReason 5 2))
      openMint = bodyOpening txEmptyMint.tfCompactNormal (Constr 0 [B (txEmptyMint.tfFields !! 5)])
      openOut = bodyOpening txOversizedOut.tfCompactNormal (Constr 0 [B (txOversizedOut.tfFields !! 2)])
      openOrd = bodyOpening txBadInputOrder.tfCompactNormal (Constr 0 [B (txBadInputOrder.tfFields !! 0)])
      openWit = witnessOpening txGoodWitness.tfCompactForced txGoodWitness.tfWitnessSetData (Constr 0 [B (txGoodWitness.tfFields !! 7)])
      openMintOod = bodyOpening txLegal.tfCompactForced (Constr 0 [B (txLegal.tfFields !! 5)])
      certRefOut = TxInInfo grammarRef (grammarCertOut txOversizedOut.tfTxId 2 txOversizedOut.tfSpec.bOutputs)
      certRefMint = TxInInfo grammarRef (grammarCertOut txLegal.tfTxId 5 txLegal.tfSpec.bMint)
      mkTx inSt outSt refs =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , referenceInputs = refs
          , outputs = [nextOut terminalHash name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      mkRed i o opOpt gOpt = Constr 1 [Constr 0 [I i, I o, opOpt, gOpt]]
      run label expect inSt outSt refs opOpt gOpt =
        let tx = mkTx inSt outSt refs
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress terminalHash) tx) opOpt gOpt)
      inMint0 = boundCoord accMint 5 0 (txCompactViewData txEmptyMint True)
      outMint0 = authItem accMint 5 0 (obsLegality False)
      goodTx = mkTx inMint0 outMint0 []
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          goodTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress terminalHash) tx) in mkRed i o (some openMint) none)
   in [ run "field 5 empty mint item -> illegal (whole view)" Accept inMint0 outMint0 [] (some openMint) none
      , run "field 2 oversized 16385B output -> illegal (whole view)" Accept (boundCoord accOut 2 0 (txCompactViewData txOversizedOut True)) (authItem accOut 2 0 (obsLegality False)) [] (some openOut) none
      , run "field 2 oversized 16385B output -> illegal (grammar cert)" Accept (boundCoord accOut 2 0 (txCompactViewData txOversizedOut True)) (authItem accOut 2 0 (obsLegality False)) [certRefOut] (some openOut) (some (I 0))
      , run "field 0 out-of-order spend input -> illegal (fixed field)" Accept (boundCoord accOrd 0 1 (txCompactViewData txBadInputOrder True)) (authItem accOrd 0 1 (obsLegality False)) [] (some openOrd) none
      , run "field 7 legal address witness -> legal (witness anchor)" Accept (boundCoord forWit 7 0 (txCompactViewData txGoodWitness False)) (authItem forWit 7 0 (obsLegality True)) [] (some openWit) none
      , run "field 5 out-of-domain item_index 2 -> ItemOutOfDomain (whole)" Accept (boundCoord forOod 5 2 (txCompactViewData txLegal False)) (authItem forOod 5 2 obsOutOfDomain) [] (some openMintOod) none
      , run "field 5 out-of-domain item_index 2 -> ItemOutOfDomain (grammar cert)" Accept (boundCoord forOod 5 2 (txCompactViewData txLegal False)) (authItem forOod 5 2 obsOutOfDomain) [certRefMint] (some openMintOod) (some (I 0))
      , run "unsupported field 6 -> static ItemOutOfDomain (no opening)" Accept (boundCoord forUnsup 6 0 (txCompactViewData txLegal False)) (authItem forUnsup 6 0 obsOutOfDomain) [] none none
      , run "unsupported field 6 carrying Some opening rejected" Reject (boundCoord forUnsup 6 0 (txCompactViewData txLegal False)) (authItem forUnsup 6 0 obsOutOfDomain) [] (some openMintOod) none
      , run "supported field 5 missing opening rejected" Reject inMint0 outMint0 [] none none
      , run "grammar cert on fixed field 0 rejected" Reject (boundCoord accOrd 0 1 (txCompactViewData txBadInputOrder True)) (authItem accOrd 0 1 (obsLegality False)) [certRefOut] (some openOrd) (some (I 0))
      ]
        <> cancelCases step2Params name (some inMint0)
        <> continueSkeleton

-- Step 3 ----------------------------------------------------------------------

step03Cases :: [Case]
step03Cases =
  let name = BS.pack cat4 <> hash28 0x36
      params = step3Params threadCs
      accSub = acceptedSubject txEmptyMint.tfTxId
      forNamed = forcedSubject txLegal.tfTxId forcedKeyBytes (Just (fiwiReason 5 0))
      forEarlier = forcedSubject txEmptyMint.tfTxId forcedKeyBytes (Just (fiwiReason 2 0))
      forLater = forcedSubject txEmptyMint.tfTxId forcedKeyBytes (Just (lenReason 7))
      forUnsup = forcedSubject txLegal.tfTxId forcedKeyBytes (Just (fiwiReason 6 0))
      stAccIllegal = authItem accSub 5 0 (obsLegality False)
      stAccLegal = authItem accSub 5 0 (obsLegality True)
      stRejNamedLegal = authItem forNamed 5 0 (obsLegality True)
      stRejWrongName = authItem forNamed 5 1 (obsLegality True)
      stRejOod = authItem forUnsup 6 0 obsOutOfDomain
      stRejAdmittedEarlier = authItem forEarlier 5 0 (obsLegality False)
      stRejBeatsLater = authItem forLater 5 0 (obsLegality False)
      mkRed tx = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]]
      run label expect st =
        let tx = finalizeBaseTx name (some st) []
         in spend params label expect tx (mkRed tx)
   in [ run "accepted + illegal item finalizes" Accept stAccIllegal
      , run "forced rejection + named legal item finalizes" Accept stRejNamedLegal
      , run "forced rejection + named out-of-domain item finalizes" Accept stRejOod
      , run "forced rejection + earlier observed illegal beats later leaf reason" Accept stRejBeatsLater
      , run "accepted + legal item refused" Reject stAccLegal
      , run "forced rejection + legal item with mismatched coordinate refused" Reject stRejWrongName
      , run "forced rejection + leaf earlier reason admits observed illegal refused" Reject stRejAdmittedEarlier
      ]
        <> cancelCases step3Params name (some stAccIllegal)
        <> finalizeChecks params name (some stAccIllegal) [] (\i o r -> Constr 1 [Constr 0 [I i, I o, I r]])

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "field_item_width_illegal"
    [ differentialPort ledger "fraud_proofs/field_item_width_illegal/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/field_item_width_illegal/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/field_item_width_illegal/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/field_item_width_illegal/step_02.main.else" (purposeCases (step2Params threadCs))
    , differentialPort ledger "fraud_proofs/field_item_width_illegal/step_03.main.spend" step03Cases
    , differentialPort ledger "fraud_proofs/field_item_width_illegal/step_03.main.else" (purposeCases (step3Params threadCs))
    ]
