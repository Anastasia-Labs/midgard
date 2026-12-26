{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @protected_output_signer_missing@ (P019:
@step_01@ and @step_02@) against the Aiken build.
-}
module Validators.FaultProofs.ProtectedOutputSignerMissing (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (bytes, cancelCases, continueCases, none, purposeCases, some, stepDatum)
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 29]

protReason :: Integer -> Data
protReason idx = Constr 29 [I idx]

wrongReason :: Data
wrongReason = Constr 23 [I 0]

payKeyHash, scriptPayHash :: ByteString
payKeyHash = hash28 0x30
scriptPayHash = hash28 0x31

-- Outputs: 0 = protected pubkey, 1 = unprotected pubkey, 2 = protected script
outProtPk, outUnprotPk, outProtScript, outUnprotBadTail, outTruncated, outMultiAssetProtPk :: ByteString
outProtPk = outputItem True False 0 payKeyHash
outUnprotPk = outputItem False False 0 payKeyHash
outProtScript = outputItem True True 0 scriptPayHash
-- Valid unprotected pubkey address followed by a malformed CBOR value tail.
outUnprotBadTail = "\xa2\x00\x58\x1d\x60" <> payKeyHash <> "\x01\xff"
-- Valid map/address header declaring 29 bytes, truncated at 17 address bytes.
outTruncated = "\xa2\x00\x58\x1d\x68" <> BS.take 16 payKeyHash
-- Canonical 20-policy multi-asset protected pubkey output (exercises O(1) prefix decode).
outMultiAssetProtPk =
  let policyEntry (i :: Word8) = "\x58\x1c" <> bytes 28 i <> "\xa1\x42" <> BS.pack [0x74, i] <> "\x01"
   in "\xa2\x00\x58\x1d\x68"
        <> payKeyHash
        <> "\x01\x82\x1a\x00\x1e\x84\x80\xb4"
        <> mconcat (policyEntry <$> [1 .. 20])

txOutputs, txBadTail, txTruncated, txMultiAsset :: TxFixture
txOutputs = mkTxFixture baseBody {bOutputs = [outProtPk, outUnprotPk, outProtScript]}
txBadTail = mkTxFixture baseBody {bOutputs = [outUnprotBadTail]}
txTruncated = mkTxFixture baseBody {bOutputs = [outTruncated]}
txMultiAsset = mkTxFixture baseBody {bOutputs = [outMultiAssetProtPk]}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7e

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x74), I 17]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

boundOutput :: Data -> Integer -> Data
boundOutput subject idx = Constr 0 [subject, I idx]

step02State :: Data -> Integer -> ByteString -> Data
step02State subject idx wsHash = Constr 0 [boundOutput subject idx, B wsHash]

scanState :: Data -> ByteString -> ByteString -> Data
scanState subject wsHash cred = Constr 0 [subject, B wsHash, B cred, B ""]

directVerdictState :: Data -> Data
directVerdictState subject = Constr 0 [subject, boolD False, boolD False]

step2Params :: CurrencySymbol -> [Data]
step2Params thread = [B scanHash, B terminalHash, B (symbolBytes thread), B fpPolicy, B grammarPolicy]

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      accSt idx = step02State (acceptedSubject txOutputs.tfTxId) idx txOutputs.tfWitnessSetHash
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc txOutputs txPhasRoot none (accSt 0)
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txOutputs txPhasRoot none (accSt 0)
      (txNeg, inclNeg) = acceptedBlockTx cat4 hdrAcc txOutputs txPhasRoot none (accSt (-1))
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txOutputs Nothing)
      (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txOutputs (Just (protReason 1)))
      (fRootWR, fMemWR) = forcedMembership forcedKey (forcedLeaf txOutputs (Just wrongReason))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFR = headerDataFor emptyRoot 0 fRootR 1 10 44 155_381
      hdrFWR = headerDataFor emptyRoot 0 fRootWR 1 10 44 155_381
      (txFV, srcFV) = forcedContinueTx cat4 hdrFV fMemV none (step02State (forcedSubject txOutputs.tfTxId forcedKeyBytes Nothing) 0 txOutputs.tfWitnessSetHash)
      (txFR, srcFR) = forcedContinueTx cat4 hdrFR fMemR none (step02State (forcedSubject txOutputs.tfTxId forcedKeyBytes (Just (protReason 1))) 1 txOutputs.tfWitnessSetHash)
      (txFRBadIdx, _) = forcedContinueTx cat4 hdrFR fMemR none (step02State (forcedSubject txOutputs.tfTxId forcedKeyBytes (Just (protReason 1))) 0 txOutputs.tfWitnessSetHash)
      (txFWR, srcFWR) = forcedContinueTx cat4 hdrFWR fMemWR none (step02State (forcedSubject txOutputs.tfTxId forcedKeyBytes (Just wrongReason)) 0 txOutputs.tfWitnessSetHash)
      contRed s idx = Constr 1 [Constr 0 [s, I idx]]
      nameAcc = threadNameFor cat4 hdrAcc
      continueSkeleton =
        continueCases "continue" (step1Params threadCs) threadCs nameAcc txDirect (acceptedContinueRed txOutputs txPhasRoot (\s -> contRed s 0))
   in [ spend (step1Params threadCs) "AcceptedSource: direct phas output_index 0" Accept txDirect (contRed (acceptedSourceArg inclDirect) 0)
      , spend (step1Params threadCs) "AcceptedSource: published-chunk output_index 0" Accept txChunk (contRed (acceptedSourceArg inclChunk) 0)
      , spend (step1Params threadCs) "AcceptedSource: negative output_index -1 binds" Accept txNeg (contRed (acceptedSourceArg inclNeg) (-1))
      , spend (step1Params threadCs) "ForcedSource: valid leaf" Accept txFV (contRed srcFV 0)
      , spend (step1Params threadCs) "ForcedSource: rejected leaf matching ProtectedOutputSignerMissing 1" Accept txFR (contRed srcFR 1)
      , spend (step1Params threadCs) "ForcedSource: mismatched output_index 0 vs reason 1 rejected" Reject txFRBadIdx (contRed srcFR 0)
      , spend (step1Params threadCs) "ForcedSource: wrong rejection reason rejected" Reject txFWR (contRed srcFWR 0)
      ]
        <> cancelCases step1Params nameAcc none
        <> continueSkeleton

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x5a
      params = step2Params threadCs
      mkRed inIdx outIdx opening outOfRange gramOpt =
        Constr 1 [Constr 0 [I inIdx, I outIdx, opening, boolD outOfRange, gramOpt]]
      mkTx inSt outTarget outSt refs =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , referenceInputs = refs
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      run label expect inSt outTarget outSt refs opening outOfRange gramOpt =
        let tx = mkTx inSt outTarget outSt refs
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress outTarget) tx) opening outOfRange gramOpt)
      accSub = acceptedSubject txOutputs.tfTxId
      forSub idx = forcedSubject txOutputs.tfTxId forcedKeyBytes (Just (protReason idx))
      forSubBadTail = forcedSubject txBadTail.tfTxId forcedKeyBytes (Just (protReason 0))
      accSubTrunc = acceptedSubject txTruncated.tfTxId
      accSubMulti = acceptedSubject txMultiAsset.tfTxId
      openNorm = bodyOpening txOutputs.tfCompactNormal (Constr 0 [B (txOutputs.tfFields !! 2)])
      openForc = bodyOpening txOutputs.tfCompactForced (Constr 0 [B (txOutputs.tfFields !! 2)])
      openForcBadTail = bodyOpening txBadTail.tfCompactForced (Constr 0 [B (txBadTail.tfFields !! 2)])
      openNormTrunc = bodyOpening txTruncated.tfCompactNormal (Constr 0 [B (txTruncated.tfFields !! 2)])
      openNormMulti = bodyOpening txMultiAsset.tfCompactNormal (Constr 0 [B (txMultiAsset.tfFields !! 2)])
      gramRefIn = TxInInfo grammarRef (grammarCertOut txOutputs.tfTxId 2 [outProtPk, outUnprotPk, outProtScript])
      inAcc0 = step02State accSub 0 txOutputs.tfWitnessSetHash
      outScanAcc = scanState accSub txOutputs.tfWitnessSetHash payKeyHash
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          (mkTx inAcc0 scanHash outScanAcc [])
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress scanHash) tx)
             in mkRed i o openNorm False none
          )
   in [ run "accepted: protected pubkey output 0 -> scan (direct)" Accept inAcc0 scanHash outScanAcc [] openNorm False none
      , run "accepted: protected pubkey output 0 -> scan (grammar cert)" Accept inAcc0 scanHash outScanAcc [gramRefIn] openNorm False (some (I 0))
      , run "forced rejection: protected pubkey output 0 -> scan" Accept (step02State (forSub 0) 0 txOutputs.tfWitnessSetHash) scanHash (scanState (forSub 0) txOutputs.tfWitnessSetHash payKeyHash) [] openForc False none
      , run "forced rejection: unprotected pubkey output 1 -> terminal direct exit" Accept (step02State (forSub 1) 1 txOutputs.tfWitnessSetHash) terminalHash (directVerdictState (forSub 1)) [] openForc False none
      , run "forced rejection: protected script output 2 -> terminal direct exit" Accept (step02State (forSub 2) 2 txOutputs.tfWitnessSetHash) terminalHash (directVerdictState (forSub 2)) [] openForc False none
      , run "accepted: unprotected pubkey output 1 direct exit refused" Reject (step02State accSub 1 txOutputs.tfWitnessSetHash) terminalHash (directVerdictState accSub) [] openNorm False none
      , run "accepted: protected script output 2 direct exit refused" Reject (step02State accSub 2 txOutputs.tfWitnessSetHash) terminalHash (directVerdictState accSub) [] openNorm False none
      , run "forced rejection: coordinate_out_of_range negative -1 short-circuits -> terminal" Accept (step02State (forSub (-1)) (-1) txOutputs.tfWitnessSetHash) terminalHash (directVerdictState (forSub (-1))) [] (Constr 0 [B "", Constr 0 [B ""]]) True none
      , run "forced rejection: coordinate_out_of_range index 3 == count (direct) -> terminal" Accept (step02State (forSub 3) 3 txOutputs.tfWitnessSetHash) terminalHash (directVerdictState (forSub 3)) [] openForc True none
      , run "forced rejection: coordinate_out_of_range index 3 == count (grammar cert) -> terminal" Accept (step02State (forSub 3) 3 txOutputs.tfWitnessSetHash) terminalHash (directVerdictState (forSub 3)) [gramRefIn] openForc True (some (I 0))
      , run "forced rejection: false coordinate_out_of_range on in-range index 2 rejected" Reject (step02State (forSub 2) 2 txOutputs.tfWitnessSetHash) terminalHash (directVerdictState (forSub 2)) [] openForc True none
      , run "accepted: coordinate_out_of_range negative -1 direct exit refused" Reject (step02State accSub (-1) txOutputs.tfWitnessSetHash) terminalHash (directVerdictState accSub) [] openNorm True none
      , run "wrong next hash (terminal instead of scan) rejected" Reject inAcc0 terminalHash outScanAcc [] openNorm False none
      , run
          "forced rejection: unprotected output with malformed value/datum tail -> terminal direct exit"
          (ProvenRedundant "7c: protected_output_signer_missing/step_02 decodes only the output address prefix; Aiken calls full decode_midgard_tx_output_cbor and crashes on a malformed value/datum tail")
          (step02State forSubBadTail 0 txBadTail.tfWitnessSetHash)
          terminalHash
          (directVerdictState forSubBadTail)
          []
          openForcBadTail
          False
          none
      , run
          "accepted: truncated output (< 4 + addrLen bytes) rejected"
          Reject
          (step02State accSubTrunc 0 txTruncated.tfWitnessSetHash)
          scanHash
          (scanState accSubTrunc txTruncated.tfWitnessSetHash payKeyHash)
          []
          openNormTrunc
          False
          none
      , run
          "accepted: 20-policy multi-asset protected pubkey output -> scan (O(1) address prefix)"
          Accept
          (step02State accSubMulti 0 txMultiAsset.tfWitnessSetHash)
          scanHash
          (scanState accSubMulti txMultiAsset.tfWitnessSetHash payKeyHash)
          []
          openNormMulti
          False
          none
      ]
        <> cancelCases step2Params name (some inAcc0)
        <> continueSkeleton

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "protected_output_signer_missing"
    [ differentialPort ledger "fraud_proofs/protected_output_signer_missing/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/protected_output_signer_missing/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/protected_output_signer_missing/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/protected_output_signer_missing/step_02.main.else" (purposeCases (step2Params threadCs))
    ]
