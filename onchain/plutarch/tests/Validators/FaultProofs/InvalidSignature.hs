{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for the @invalid_signature@ fault-proof family (P018:
@step_01@ and @step_02@) against the Aiken build.
-}
module Validators.FaultProofs.InvalidSignature (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (Roles (..), bytes, cancelCases, continueCases, inline, none, purposeCases, roles, some, stepDatum)
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 7]

sigInvalidReason :: Integer -> Data
sigInvalidReason idx = Constr 7 [I idx]

wrongReason :: Data
wrongReason = Constr 2 []

-- Witness index 0: valid Ed25519 signature over baseTxId; index 1: invalid signature.
txMixed, txAllValid, txAllBad, txForgedWs, txBadCode :: TxFixture
txMixed = mkTxFixture baseBody {bAddrWits = [witnessItem validVkey validSig, witnessItem otherVkey badSig]}
txAllValid = mkTxFixture baseBody {bAddrWits = [witnessItem validVkey validSig]}
txAllBad = mkTxFixture baseBody {bAddrWits = [witnessItem otherVkey badSig]}
txForgedWs = mkTxFixture baseBody {bAddrWits = [witnessItem (bytes 32 0x90) badSig]}
txBadCode = mkTxFixture baseBody {bAddrWits = [witnessItem otherVkey badSig], bValidityCode = 1}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7d

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x73), I 13]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

state2 :: Data -> ByteString -> Data
state2 subject wsHash = Constr 0 [subject, B wsHash]

-- Note: invalid_signature/step_02 puts threadPolicy FIRST!
step2Params :: Roles -> [Data]
step2Params r = [B (symbolBytes r.threadPolicy), B (symbolBytes r.proofPolicy), toData r.proofAddress, B fpPolicy]

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      accSt = state2 (acceptedSubject txMixed.tfTxId) txMixed.tfWitnessSetHash
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc txMixed txPhasRoot none accSt
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txMixed txPhasRoot none accSt
      (txPriorSome, inclPriorSome) = acceptedBlockTx cat4 hdrAcc txMixed txPhasRoot (some (I 1)) accSt
      (txInvCode, inclInvCode) = acceptedBlockTx cat4 hdrAcc txBadCode txPhasRoot none (state2 (acceptedSubject txBadCode.tfTxId) txBadCode.tfWitnessSetHash)
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txAllBad Nothing)
      (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txAllValid (Just (sigInvalidReason 0)))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFR = headerDataFor emptyRoot 0 fRootR 1 10 44 155_381
      (txFV, srcFV) = forcedContinueTx cat4 hdrFV fMemV none (state2 (forcedSubject txAllBad.tfTxId forcedKeyBytes Nothing) txAllBad.tfWitnessSetHash)
      (txFR, srcFR) = forcedContinueTx cat4 hdrFR fMemR none (state2 (forcedSubject txAllValid.tfTxId forcedKeyBytes (Just (sigInvalidReason 0))) txAllValid.tfWitnessSetHash)
      (txFPriorSome, srcFPriorSome) = forcedContinueTx cat4 hdrFV fMemV (some (I 1)) (state2 (forcedSubject txAllBad.tfTxId forcedKeyBytes Nothing) txAllBad.tfWitnessSetHash)
      contRed s = Constr 1 [Constr 0 [s]]
      nameAcc = threadNameFor cat4 hdrAcc
      txWrongWsHash = txDirect {outputs = [nextOut nextHash nameAcc (stepDatum (some (state2 (acceptedSubject txMixed.tfTxId) (bytes 32 0xaa))))]}
      continueSkeleton =
        continueCases "continue" (step1Params threadCs) threadCs nameAcc txDirect (acceptedContinueRed txMixed txPhasRoot contRed)
   in [ spend (step1Params threadCs) "AcceptedSource: direct phas" Accept txDirect (contRed (acceptedSourceArg inclDirect))
      , spend (step1Params threadCs) "AcceptedSource: published-chunk" Accept txChunk (contRed (acceptedSourceArg inclChunk))
      , spend (step1Params threadCs) "AcceptedSource: prior Some state rejected" Reject txPriorSome (contRed (acceptedSourceArg inclPriorSome))
      , spend (step1Params threadCs) "AcceptedSource: validity_code 1 rejected" Reject txInvCode (contRed (acceptedSourceArg inclInvCode))
      , spend (step1Params threadCs) "AcceptedSource: wrong witness_set_hash rejected" Reject txWrongWsHash (contRed (acceptedSourceArg inclDirect))
      , spend (step1Params threadCs) "ForcedSource: valid leaf" Accept txFV (contRed srcFV)
      , spend (step1Params threadCs) "ForcedSource: rejected leaf" Accept txFR (contRed srcFR)
      , spend (step1Params threadCs) "ForcedSource: prior Some state rejected" Reject txFPriorSome (contRed srcFPriorSome)
      ]
        <> cancelCases step1Params nameAcc none
        <> continueSkeleton

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x5a
      params = step2Params roles
      mkRed inIdx outIdx proofIdx opening witIdx = Constr 1 [Constr 0 [I inIdx, I outIdx, I proofIdx, opening, I witIdx]]
      run label expect st refs opening witIdx =
        let tx = finalizeBaseTx name (some st) refs
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)) opening witIdx)
      openNorm tf = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (Constr 0 [B (tf.tfFields !! 7)])
      openForc tf = witnessOpening tf.tfCompactForced tf.tfWitnessSetData (Constr 0 [B (tf.tfFields !! 7)])
      accSt tf = state2 (acceptedSubject tf.tfTxId) tf.tfWitnessSetHash
      forSt tf r = state2 (forcedSubject tf.tfTxId forcedKeyBytes (Just r)) tf.tfWitnessSetHash
      rawOut = TxInInfo rawRef (TxOut (scriptAddress ownScript) (adaValue 2_000_000) (inline (B (txMixed.tfFields !! 7))) Nothing)
      refOpening = witnessOpening txMixed.tfCompactNormal txMixed.tfWitnessSetData (Constr 1 [I 0])
      mismatchPreimageOpening = witnessOpening txMixed.tfCompactNormal txMixed.tfWitnessSetData (Constr 0 [B "\x80"])
      -- Both-sides forgery: txForgedWs has identical txId to txAllValid, but different witness_set_hash
      forgedBothOpening = openNorm txForgedWs
   in [ run "accepted: invalid signature at index 1 finalizes" Accept (accSt txMixed) [] (openNorm txMixed) 1
      , run "accepted: tier-2 ref-input invalid signature finalizes" Accept (accSt txMixed) [rawOut] refOpening 1
      , run "accepted: valid Ed25519 signature at index 0 rejected" Reject (accSt txMixed) [] (openNorm txMixed) 0
      , run "accepted: witness index -1 out of range rejected" Reject (accSt txMixed) [] (openNorm txMixed) (-1)
      , run "accepted: witness index == count out of range rejected" Reject (accSt txMixed) [] (openNorm txMixed) 2
      , run "accepted: mismatched field-7 preimage rejected" Reject (accSt txMixed) [] mismatchPreimageOpening 1
      , run "accepted: both-sides forged compact + witness_set rejected" Reject (accSt txAllValid) [] forgedBothOpening 0
      , run "accepted: body opening rejected on witness anchor" Reject (accSt txMixed) [] (bodyOpening txMixed.tfCompactNormal (Constr 0 [B (txMixed.tfFields !! 7)])) 1
      , run "forced rejection: valid Ed25519 signature at index 0 contradicts and finalizes" Accept (forSt txMixed (sigInvalidReason 0)) [] (openForc txMixed) 0
      , run "forced rejection: out-of-range witness index -1 contradicts and finalizes" Accept (forSt txMixed (sigInvalidReason (-1))) [] (openForc txMixed) (-1)
      , run "forced rejection: out-of-range witness index 2 contradicts and finalizes" Accept (forSt txMixed (sigInvalidReason 2)) [] (openForc txMixed) 2
      , run "forced rejection: truly invalid signature at index 1 rejected" Reject (forSt txMixed (sigInvalidReason 1)) [] (openForc txMixed) 1
      , run "forced rejection: witness_index mismatch with reason rejected" Reject (forSt txMixed (sigInvalidReason 0)) [] (openForc txMixed) 1
      , run "forced rejection: wrong rejection reason rejected" Reject (forSt txMixed wrongReason) [] (openForc txMixed) 0
      ]
        <> finalizeChecks params name (some (accSt txMixed)) [] (\i o p -> mkRed i o p (openNorm txMixed) 1)
        <> cancelCases (\r -> step2Params roles {threadPolicy = r}) name (some (accSt txMixed))

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "invalid_signature"
    [ differentialPort ledger "fraud_proofs/invalid_signature/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/invalid_signature/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/invalid_signature/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/invalid_signature/step_02.main.else" (purposeCases (step2Params roles))
    ]
