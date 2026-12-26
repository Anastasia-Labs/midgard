{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @observers_forbidden_on_untagged_network@ (P017:
@step_01@ and @step_02@) against the Aiken build.
-}
module Validators.FaultProofs.ObserversForbidden (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (Roles (..), bytes, cancelCases, continueCases, none, purposeCases, roles, some, stepDatum)
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 24]

obsReason, wrongReason :: Data
obsReason = Constr 15 []
wrongReason = Constr 2 []

obsHash :: ByteString
obsHash = hash28 0x51

badTx, nativeOnlyTx, taggedTx, noObsTx :: TxFixture
-- Untagged (255) + present SIH + 1 observer => fault holds
badTx = mkTxFixture baseBody {bNetworkId = 255, bScriptIntegrityHash = nonEmptySih, bObservers = [obsHash]}
-- Untagged (255) + empty SIH + 1 observer => native-only, fault does NOT hold
nativeOnlyTx = mkTxFixture baseBody {bNetworkId = 255, bScriptIntegrityHash = emptySih, bObservers = [obsHash]}
-- Tagged (0) + present SIH + 1 observer => fault does NOT hold
taggedTx = mkTxFixture baseBody {bNetworkId = 0, bScriptIntegrityHash = nonEmptySih, bObservers = [obsHash]}
-- Untagged (255) + present SIH + 0 observers => fault does NOT hold
noObsTx = mkTxFixture baseBody {bNetworkId = 255, bScriptIntegrityHash = nonEmptySih, bObservers = []}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7b

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x71), I 9]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

stateV1 :: Data -> Integer -> Data
stateV1 subject netId = Constr 0 [subject, I netId]

step01Cases :: [Case]
step01Cases =
  let (fRootValid, fMemValid) = forcedMembership forcedKey (forcedLeaf badTx Nothing)
      (fRootRej, fMemRej) = forcedMembership forcedKey (forcedLeaf nativeOnlyTx (Just obsReason))
      (fRootWrongR, fMemWrongR) = forcedMembership forcedKey (forcedLeaf nativeOnlyTx (Just wrongReason))
      hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      hdrFValid = headerDataFor emptyRoot 0 fRootValid 1 10 44 155_381
      hdrFRej = headerDataFor emptyRoot 0 fRootRej 1 10 44 155_381
      hdrFWrongR = headerDataFor emptyRoot 0 fRootWrongR 1 10 44 155_381
      accState = stateV1 (acceptedSubject badTx.tfTxId) 255
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc badTx txPhasRoot none accState
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc badTx txPhasRoot none accState
      (txTagged, inclTagged) = acceptedBlockTx cat4 hdrAcc taggedTx txPhasRoot none (stateV1 (acceptedSubject taggedTx.tfTxId) 0)
      (txFValid, srcFValid) = forcedContinueTx cat4 hdrFValid fMemValid none (stateV1 (forcedSubject badTx.tfTxId forcedKeyBytes Nothing) 255)
      (txFRej, srcFRej) = forcedContinueTx cat4 hdrFRej fMemRej none (stateV1 (forcedSubject nativeOnlyTx.tfTxId forcedKeyBytes (Just obsReason)) 255)
      (txFWrongR, srcFWrongR) = forcedContinueTx cat4 hdrFWrongR fMemWrongR none (stateV1 (forcedSubject nativeOnlyTx.tfTxId forcedKeyBytes (Just wrongReason)) 255)
      contRed s = Constr 1 [Constr 0 [s]]
      nameAcc = threadNameFor cat4 hdrAcc
      txWrongNet = txDirect {outputs = [nextOut nextHash nameAcc (stepDatum (some (stateV1 (acceptedSubject badTx.tfTxId) 0)))]}
      continueSkeleton =
        continueCases "continue" (step1Params threadCs) threadCs nameAcc txDirect (acceptedContinueRed badTx txPhasRoot contRed)
   in [ spend (step1Params threadCs) "AcceptedSource: untagged network 255 direct" Accept txDirect (contRed (acceptedSourceArg inclDirect))
      , spend (step1Params threadCs) "AcceptedSource: untagged network 255 published-chunk" Accept txChunk (contRed (acceptedSourceArg inclChunk))
      , spend (step1Params threadCs) "AcceptedSource: tagged network 0" Accept txTagged (contRed (acceptedSourceArg inclTagged))
      , spend (step1Params threadCs) "AcceptedSource: mismatched network_id in output state" Reject txWrongNet (contRed (acceptedSourceArg inclDirect))
      , spend (step1Params threadCs) "ForcedSource: valid leaf" Accept txFValid (contRed srcFValid)
      , spend (step1Params threadCs) "ForcedSource: rejected leaf with ObserversForbidden" Accept txFRej (contRed srcFRej)
      , spend (step1Params threadCs) "ForcedSource: wrong rejection reason rejected" Reject txFWrongR (contRed srcFWrongR)
      ]
        <> cancelCases step1Params nameAcc none
        <> continueSkeleton

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x5a
      params = step2FinalParams roles
      mkRed inIdx outIdx proofIdx opening = Constr 1 [Constr 0 [I inIdx, I outIdx, I proofIdx, opening]]
      mkShortRed inIdx outIdx proofIdx compact = Constr 1 [Constr 1 [I inIdx, I outIdx, I proofIdx, B compact]]
      run label expect st opening =
        let tx = finalizeBaseTx name (some st) []
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)) opening)
      runShort label expect st compact =
        let tx = finalizeBaseTx name (some st) []
         in spend params label expect tx (mkShortRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)) compact)
      openNorm tf = bodyOpening tf.tfCompactNormal (Constr 0 [B (tf.tfFields !! 3)])
      openForc tf = bodyOpening tf.tfCompactForced (Constr 0 [B (tf.tfFields !! 3)])
      accSt tf = stateV1 (acceptedSubject tf.tfTxId) tf.tfSpec.bNetworkId
      forSt tf = stateV1 (forcedSubject tf.tfTxId forcedKeyBytes (Just obsReason)) tf.tfSpec.bNetworkId
   in [ run "accepted: untagged + present SIH + observers finalizes" Accept (accSt badTx) (openNorm badTx)
      , run "accepted: native-only (empty SIH) with observers on 255 rejected" Reject (accSt nativeOnlyTx) (openNorm nativeOnlyTx)
      , run "accepted: tagged network 0 with observers + present SIH rejected" Reject (accSt taggedTx) (openNorm taggedTx)
      , run "accepted: untagged + present SIH + zero observers rejected" Reject (accSt noObsTx) (openNorm noObsTx)
      , run "accepted: mismatched state.network_id rejected" Reject (stateV1 (acceptedSubject badTx.tfTxId) 0) (openNorm badTx)
      , run "accepted: witness opening rejected" Reject (accSt badTx) (witnessOpening badTx.tfCompactNormal badTx.tfWitnessSetData (Constr 0 [B (badTx.tfFields !! 3)]))
      , run "forced rejection: native-only (empty SIH) contradicts and finalizes" Accept (forSt nativeOnlyTx) (openForc nativeOnlyTx)
      , run "forced rejection: tagged network 0 contradicts and finalizes" Accept (forSt taggedTx) (openForc taggedTx)
      , run "forced rejection: zero observers contradicts and finalizes" Accept (forSt noObsTx) (openForc noObsTx)
      , run "forced rejection: genuine fault rejected" Reject (forSt badTx) (openForc badTx)
      , runShort "forced rejection short-circuit: tagged network 0 convicts without field 3" Accept (forSt taggedTx) taggedTx.tfCompactForced
      , runShort "forced rejection short-circuit: empty SIH convicts without field 3" Accept (forSt nativeOnlyTx) nativeOnlyTx.tfCompactForced
      , runShort "forced rejection short-circuit: untagged + present SIH refused (must open field 3)" Reject (forSt badTx) badTx.tfCompactForced
      , runShort "forced rejection short-circuit: untagged + present SIH zero observers refused" Reject (forSt noObsTx) noObsTx.tfCompactForced
      , runShort "accepted short-circuit refused" Reject (accSt taggedTx) taggedTx.tfCompactNormal
      , runShort "forced rejection short-circuit: mismatched state.network_id refused" Reject (stateV1 (forcedSubject taggedTx.tfTxId forcedKeyBytes (Just obsReason)) 255) taggedTx.tfCompactForced
      ]
        <> finalizeChecks params name (some (accSt badTx)) [] (\i o p -> mkRed i o p (openNorm badTx))
        <> cancelCases (\r -> step2FinalParams roles {threadPolicy = r}) name (some (accSt badTx))

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "observers_forbidden_on_untagged_network"
    [ differentialPort ledger "fraud_proofs/observers_forbidden_on_untagged_network/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/observers_forbidden_on_untagged_network/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/observers_forbidden_on_untagged_network/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/observers_forbidden_on_untagged_network/step_02.main.else" (purposeCases (step2FinalParams roles))
    ]
