{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for the @zero_input@ fault-proof family (P015:
@step_01@ and @step_02@) against the Aiken build.
-}
module Validators.FaultProofs.ZeroInput (tests) where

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
cat4 = [0, 0, 0, 5]

emptyInputsReason, wrongReason :: Data
emptyInputsReason = Constr 2 []
wrongReason = Constr 6 []

zeroTx, validTx, invalidCodeTx :: TxFixture
zeroTx = mkTxFixture baseBody {bInputs = []}
validTx = mkTxFixture baseBody
invalidCodeTx = mkTxFixture baseBody {bInputs = [], bValidityCode = 1}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7a

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x70), I 7]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

stateV1 :: Data -> Data
stateV1 subject = Constr 0 [subject]

step01Cases :: [Case]
step01Cases =
  let (fRootValid, fMemValid) = forcedMembership forcedKey (forcedLeaf zeroTx Nothing)
      (fRootRej, fMemRej) = forcedMembership forcedKey (forcedLeaf validTx (Just emptyInputsReason))
      (fRootWrongR, fMemWrongR) = forcedMembership forcedKey (forcedLeaf validTx (Just wrongReason))
      hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      hdrFValid = headerDataFor emptyRoot 0 fRootValid 1 10 44 155_381
      hdrFRej = headerDataFor emptyRoot 0 fRootRej 1 10 44 155_381
      hdrFWrongR = headerDataFor emptyRoot 0 fRootWrongR 1 10 44 155_381
      accState = stateV1 (acceptedSubject zeroTx.tfTxId)
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc zeroTx txPhasRoot none accState
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc zeroTx txPhasRoot none accState
      (txInvCode, inclInvCode) = acceptedBlockTx cat4 hdrAcc invalidCodeTx txPhasRoot none (stateV1 (acceptedSubject invalidCodeTx.tfTxId))
      (txPriorSome, inclPriorSome) = acceptedBlockTx cat4 hdrAcc zeroTx txPhasRoot (some (I 1)) accState
      (txFValid, srcFValid) = forcedContinueTx cat4 hdrFValid fMemValid none (stateV1 (forcedSubject zeroTx.tfTxId forcedKeyBytes Nothing))
      (txFRej, srcFRej) = forcedContinueTx cat4 hdrFRej fMemRej none (stateV1 (forcedSubject validTx.tfTxId forcedKeyBytes (Just emptyInputsReason)))
      (txFWrongR, srcFWrongR) = forcedContinueTx cat4 hdrFWrongR fMemWrongR none (stateV1 (forcedSubject validTx.tfTxId forcedKeyBytes (Just wrongReason)))
      (txFForgedHdr, _) = forcedContinueTx cat4 hdrAcc fMemValid none (stateV1 (forcedSubject zeroTx.tfTxId forcedKeyBytes Nothing))
      contRed s = Constr 1 [Constr 0 [s]]
      nameAcc = threadNameFor cat4 hdrAcc
      txWrongHash = txDirect {outputs = [nextOut (hash28 0x99) nameAcc (stepDatum (some accState))]}
      txWrongState = txDirect {outputs = [nextOut nextHash nameAcc (stepDatum (some (stateV1 (acceptedSubject (bytes 32 0xff)))))]}
      (_, inclForgedRoot) = acceptedChunkedBlockTx cat4 hdrAcc zeroTx (bytes 32 0x40) none accState
      continueSkeleton =
        continueCases "continue" (step1Params threadCs) threadCs nameAcc txDirect (acceptedContinueRed zeroTx txPhasRoot contRed)
   in [ spend (step1Params threadCs) "AcceptedSource: direct phas" Accept txDirect (contRed (acceptedSourceArg inclDirect))
      , spend (step1Params threadCs) "AcceptedSource: published-chunk" Accept txChunk (contRed (acceptedSourceArg inclChunk))
      , spend (step1Params threadCs) "AcceptedSource: prior Some state ignored" Accept txPriorSome (contRed (acceptedSourceArg inclPriorSome))
      , spend (step1Params threadCs) "AcceptedSource: validity_code 1 rejected" Reject txInvCode (contRed (acceptedSourceArg inclInvCode))
      , spend (step1Params threadCs) "AcceptedSource: wrong next step hash" Reject txWrongHash (contRed (acceptedSourceArg inclDirect))
      , spend (step1Params threadCs) "AcceptedSource: wrong output state" Reject txWrongState (contRed (acceptedSourceArg inclDirect))
      , spend (step1Params threadCs) "AcceptedSource: forged chunked root" Reject txChunk (contRed (acceptedSourceArg inclForgedRoot))
      , spend (step1Params threadCs) "ForcedSource: valid leaf" Accept txFValid (contRed srcFValid)
      , spend (step1Params threadCs) "ForcedSource: rejected leaf with EmptyInputs" Accept txFRej (contRed srcFRej)
      , spend (step1Params threadCs) "ForcedSource: wrong rejection reason rejected" Reject txFWrongR (contRed srcFWrongR)
      , spend (step1Params threadCs) "ForcedSource: forged header forced root rejected" Reject txFForgedHdr (contRed (forcedSourceArg 0 0 hdrAcc fMemValid))
      ]
        <> cancelCases step1Params nameAcc none
        <> continueSkeleton

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x5a
      params = step2FinalParams roles
      mkRed inIdx outIdx proofIdx opening = Constr 1 [Constr 0 [I inIdx, I outIdx, I proofIdx, opening]]
      run label expect st refs opening =
        let tx = finalizeBaseTx name (some st) refs
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)) opening)
      stAccZero = stateV1 (acceptedSubject zeroTx.tfTxId)
      stAccValid = stateV1 (acceptedSubject validTx.tfTxId)
      stForZero = stateV1 (forcedSubject zeroTx.tfTxId forcedKeyBytes (Just emptyInputsReason))
      stForValid = stateV1 (forcedSubject validTx.tfTxId forcedKeyBytes (Just emptyInputsReason))
      inlineZero = bodyOpening zeroTx.tfCompactNormal (Constr 0 [B (zeroTx.tfFields !! 0)])
      inlineValid = bodyOpening validTx.tfCompactNormal (Constr 0 [B (validTx.tfFields !! 0)])
      inlineForgedEmpty = bodyOpening validTx.tfCompactNormal (Constr 0 [B (zeroTx.tfFields !! 0)])
      inlineForcedZero = bodyOpening zeroTx.tfCompactForced (Constr 0 [B (zeroTx.tfFields !! 0)])
      inlineForcedValid = bodyOpening validTx.tfCompactForced (Constr 0 [B (validTx.tfFields !! 0)])
      rawOut = TxInInfo rawRef (TxOut (scriptAddress ownScript) (adaValue 2_000_000) (inline (B (zeroTx.tfFields !! 0))) Nothing)
      refOpening = bodyOpening zeroTx.tfCompactNormal (Constr 1 [I 0])
      witnessWrongOpening = witnessOpening zeroTx.tfCompactNormal zeroTx.tfWitnessSetData (Constr 0 [B (zeroTx.tfFields !! 0)])
   in [ run "accepted: empty field 0 finalizes" Accept stAccZero [] inlineZero
      , run "accepted: tier-2 ref-input empty field 0 finalizes" Accept stAccZero [rawOut] refOpening
      , run "accepted: non-empty field 0 rejected" Reject stAccValid [] inlineValid
      , run "accepted: substituted empty preimage on spending tx rejected" Reject stAccValid [] inlineForgedEmpty
      , run "accepted: witness opening rejected on body anchor" Reject stAccZero [] witnessWrongOpening
      , run "forced rejection: non-empty field 0 contradicts and finalizes" Accept stForValid [] inlineForcedValid
      , run "forced rejection: truly empty field 0 rejected" Reject stForZero [] inlineForcedZero
      ]
        <> finalizeChecks params name (some stAccZero) [] (\i o p -> mkRed i o p inlineZero)
        <> cancelCases (\r -> step2FinalParams roles {threadPolicy = r}) name (some stAccZero)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "zero_input"
    [ differentialPort ledger "fraud_proofs/zero_input/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/zero_input/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/zero_input/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/zero_input/step_02.main.else" (purposeCases (step2FinalParams roles))
    ]
