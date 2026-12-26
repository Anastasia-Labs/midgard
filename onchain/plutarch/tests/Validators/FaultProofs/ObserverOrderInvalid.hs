{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @observer_order_invalid@ (P032: @step_01@ through
@step_04@) and the byte-identical @mint_declared_asset_limit/step_04@ against
the Aiken build.
-}
module Validators.FaultProofs.ObserverOrderInvalid (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (be, blake)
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
cat4 = [0, 0, 0, 0x25]

obsReason :: Integer -> Data
obsReason idx = Constr 16 [I idx]

wrongReason :: Data
wrongReason = Constr 1 [I 3, I 0]

obsA, obsB, obsC :: ByteString
obsA = bytes 28 0x10
obsB = bytes 28 0x20
obsC = bytes 28 0x30

txOrdered, txDup, txDesc, txEmpty :: TxFixture
txOrdered = mkTxFixture baseBody {bObservers = [obsA, obsB, obsC]}
txDup = mkTxFixture baseBody {bObservers = [obsA, obsA, obsC]}
txDesc = mkTxFixture baseBody {bObservers = [obsC, obsB]}
txEmpty = mkTxFixture baseBody {bObservers = []}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7e

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x74), I 32]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

boundAuthState :: Data -> Integer -> Data
boundAuthState subject idx = Constr 0 [Constr 0 [subject, I idx]]

reservedAuthState :: Data -> Integer -> Data
reservedAuthState subject idx = Constr 1 [Constr 0 [subject, I idx]]

scanState :: Data -> Integer -> ByteString -> Integer -> ByteString -> Integer -> Data
scanState subject idx ckHash seen prevObs outcome =
  Constr 0 [subject, I idx, B ckHash, I seen, B prevObs, I outcome]

decisionState :: Data -> Integer -> Bool -> Data
decisionState subject idx violation = Constr 0 [subject, I idx, boolD violation]

walkCkBytes :: ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> ByteString
walkCkBytes tid fieldIdx total count nextIdx nextOff =
  "\x86\x58\x20"
    <> tid
    <> "\x41"
    <> BS.singleton (fromInteger fieldIdx)
    <> "\x43\x00"
    <> be 2 total
    <> "\x43\x00"
    <> be 2 count
    <> "\x43\x00"
    <> be 2 nextIdx
    <> "\x43\x00"
    <> be 2 nextOff

walkCkHash :: ByteString -> ByteString
walkCkHash ck = blake ("MidgardFieldWalkCheckpointV1" <> ck)

step2Params :: CurrencySymbol -> [Data]
step2Params thread = [B nextHash, B (symbolBytes thread), B fpPolicy]

step3Params :: CurrencySymbol -> [Data]
step3Params thread = [B terminalHash, B (symbolBytes thread), B fpPolicy]

step4Params :: CurrencySymbol -> [Data]
step4Params thread = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes thread)]

-- Step 1 ----------------------------------------------------------------------

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      accSt idx = boundAuthState (acceptedSubject txDup.tfTxId) idx
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc txDup txPhasRoot none (accSt 1)
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txDup txPhasRoot none (accSt 1)
      (txZeroAcc, inclZeroAcc) = acceptedBlockTx cat4 hdrAcc txDup txPhasRoot none (accSt 0)
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txDup Nothing)
      (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txOrdered (Just (obsReason 0)))
      (fRootNeg, fMemNeg) = forcedMembership forcedKey (forcedLeaf txOrdered (Just (obsReason (-1))))
      (fRootWR, fMemWR) = forcedMembership forcedKey (forcedLeaf txOrdered (Just wrongReason))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFR = headerDataFor emptyRoot 0 fRootR 1 10 44 155_381
      hdrFNeg = headerDataFor emptyRoot 0 fRootNeg 1 10 44 155_381
      hdrFWR = headerDataFor emptyRoot 0 fRootWR 1 10 44 155_381
      (txFV, srcFV) = forcedContinueTx cat4 hdrFV fMemV none (boundAuthState (forcedSubject txDup.tfTxId forcedKeyBytes Nothing) 1)
      (txFR, srcFR) = forcedContinueTx cat4 hdrFR fMemR none (boundAuthState (forcedSubject txOrdered.tfTxId forcedKeyBytes (Just (obsReason 0))) 0)
      (txFNeg, srcFNeg) = forcedContinueTx cat4 hdrFNeg fMemNeg none (boundAuthState (forcedSubject txOrdered.tfTxId forcedKeyBytes (Just (obsReason (-1)))) (-1))
      (txFWR, srcFWR) = forcedContinueTx cat4 hdrFWR fMemWR none (boundAuthState (forcedSubject txOrdered.tfTxId forcedKeyBytes (Just wrongReason)) 0)
      mkRed src idx = Constr 1 [Constr 0 [src, I idx]]
      params = step1Params threadCs
      name = threadNameFor cat4 hdrAcc
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          txDirect
          (acceptedContinueRed txDup txPhasRoot (\s -> mkRed s 1))
   in [ spend params "AcceptedSource: direct phas observer_index 1" Accept txDirect (mkRed (acceptedSourceArg inclDirect) 1)
      , spend params "AcceptedSource: published-chunk observer_index 1" Accept txChunk (mkRed (acceptedSourceArg inclChunk) 1)
      , spend params "AcceptedSource: observer_index 0 rejected" Reject txZeroAcc (mkRed (acceptedSourceArg inclZeroAcc) 0)
      , spend params "ForcedSource: valid leaf observer_index 1" Accept txFV (mkRed srcFV 1)
      , spend params "ForcedSource: rejected leaf matching ObserverOrderInvalid 0" Accept txFR (mkRed srcFR 0)
      , spend params "ForcedSource: rejected leaf negative observer_index -1 binds" Accept txFNeg (mkRed srcFNeg (-1))
      , spend params "ForcedSource: wrong rejection reason rejected" Reject txFWR (mkRed srcFWR 0)
      , spend params "ForcedSource: mismatched observer_index vs reason rejected" Reject txFR (mkRed srcFR 1)
      ]
        <> cancelCases step1Params name none
        <> continueSkeleton

-- Step 2 ----------------------------------------------------------------------

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x32
      params = step2Params threadCs
      f3 = txDup.tfFields !! 3
      ck0 = walkCkBytes txDup.tfTxId 3 (toInteger (BS.length f3)) 3 0 1
      ckHash0 = walkCkHash ck0
      accSub = acceptedSubject txDup.tfTxId
      openNorm = bodyOpening txDup.tfCompactNormal (Constr 0 [B f3])
      inSt = boundAuthState accSub 1
      outSt = scanState accSub 1 ckHash0 0 "" 0
      mkTx inp out =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inp))]
          , outputs = [nextOut nextHash name (stepDatum (some out))]
          , signatories = [prover]
          }
      mkRed i o op = Constr 1 [Constr 0 [I i, I o, op]]
      goodTx = mkTx inSt outSt
      resInTx = mkTx (reservedAuthState accSub 1) outSt
      badOutTx = mkTx inSt (scanState accSub 1 (bytes 32 0xff) 0 "" 0)
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          goodTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in mkRed i o openNorm)
   in [ spend params "opens field 3 walk checkpoint" Accept goodTx (mkRed (inputAt goodTx) (outputAtAddr (scriptAddress nextHash) goodTx) openNorm)
      , spend params "Reserved action rejected" Reject goodTx (Constr 1 [Constr 1 []])
      , spend params "Reserved input state rejected" Reject resInTx (mkRed (inputAt resInTx) (outputAtAddr (scriptAddress nextHash) resInTx) openNorm)
      , spend params "substituted checkpoint_hash rejected" Reject badOutTx (mkRed (inputAt badOutTx) (outputAtAddr (scriptAddress nextHash) badOutTx) openNorm)
      ]
        <> cancelCases step2Params name (some inSt)
        <> continueSkeleton

-- Step 3 ----------------------------------------------------------------------

step03Cases :: [Case]
step03Cases =
  let name = BS.pack cat4 <> hash28 0x33
      params = step3Params threadCs
      f3Dup = txDup.tfFields !! 3
      f3Ord = txOrdered.tfFields !! 3
      f3Desc = txDesc.tfFields !! 3
      f3Emp = txEmpty.tfFields !! 3
      ckDup0 = walkCkBytes txDup.tfTxId 3 (toInteger (BS.length f3Dup)) 3 0 1
      ckDup1 = walkCkBytes txDup.tfTxId 3 (toInteger (BS.length f3Dup)) 3 1 31
      ckOrd0 = walkCkBytes txOrdered.tfTxId 3 (toInteger (BS.length f3Ord)) 3 0 1
      ckDesc0 = walkCkBytes txDesc.tfTxId 3 (toInteger (BS.length f3Desc)) 2 0 1
      ckEmp0 = walkCkBytes txEmpty.tfTxId 3 (toInteger (BS.length f3Emp)) 0 0 1
      openDup = bodyOpening txDup.tfCompactNormal (Constr 0 [B f3Dup])
      openDupF = bodyOpening txDup.tfCompactForced (Constr 0 [B f3Dup])
      openOrd = bodyOpening txOrdered.tfCompactForced (Constr 0 [B f3Ord])
      openDesc = bodyOpening txDesc.tfCompactNormal (Constr 0 [B f3Desc])
      openEmp = bodyOpening txEmpty.tfCompactForced (Constr 0 [B f3Emp])
      accDup = acceptedSubject txDup.tfTxId
      accDesc = acceptedSubject txDesc.tfTxId
      forDup idx = forcedSubject txDup.tfTxId forcedKeyBytes (Just (obsReason idx))
      forOrd idx = forcedSubject txOrdered.tfTxId forcedKeyBytes (Just (obsReason idx))
      forEmp idx = forcedSubject txEmpty.tfTxId forcedKeyBytes (Just (obsReason idx))
      mkTx inS target outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inS))]
          , outputs = [nextOut target name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed i o op ck b = Constr 1 [Constr 0 [I i, I o, op, B ck, I b]]
      run label expect inS target outS op ck b =
        let tx = mkTx inS target outS
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress target) tx) op ck b)
      inDup0 = scanState accDup 1 (walkCkHash ckDup0) 0 "" 0
      outDupMid = scanState accDup 1 (walkCkHash ckDup1) 1 obsA 0
      outDupDec = decisionState accDup 1 True
      goodTx = mkTx inDup0 terminalHash outDupDec
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          goodTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress terminalHash) tx) in mkRed i o openDup ckDup0 4)
   in [ run "duplicate observer at index 1 -> violation True" Accept inDup0 terminalHash outDupDec openDup ckDup0 4
      , run "descending observer at index 1 -> violation True" Accept (scanState accDesc 1 (walkCkHash ckDesc0) 0 "" 0) terminalHash (decisionState accDesc 1 True) openDesc ckDesc0 4
      , run "budget 1 self-loops after item 0" Accept inDup0 ownScript outDupMid openDup ckDup0 1
      , run "resumed scan at item 1 reaches violation True" Accept outDupMid terminalHash outDupDec openDup ckDup1 1
      , run "ordered observer at index 2 -> violation False" Accept (scanState (forOrd 2) 2 (walkCkHash ckOrd0) 0 "" 0) terminalHash (decisionState (forOrd 2) 2 False) openOrd ckOrd0 4
      , run "ordinal 0 on non-empty field -> violation False" Accept (scanState (forOrd 0) 0 (walkCkHash ckOrd0) 0 "" 0) terminalHash (decisionState (forOrd 0) 0 False) openOrd ckOrd0 4
      , run "negative ordinal -1 exhausts -> violation False" Accept (scanState (forOrd (-1)) (-1) (walkCkHash ckOrd0) 0 "" 0) terminalHash (decisionState (forOrd (-1)) (-1) False) openOrd ckOrd0 1
      , run "out-of-range ordinal 5 exhausts -> violation False" Accept (scanState (forOrd 5) 5 (walkCkHash ckOrd0) 0 "" 0) terminalHash (decisionState (forOrd 5) 5 False) openOrd ckOrd0 4
      , run "forced rejection: out-of-range ordinal 5 with earlier violation at 1 -> O(1) violation False" Accept (scanState (forDup 5) 5 (walkCkHash ckDup0) 0 "" 0) terminalHash (decisionState (forDup 5) 5 False) openDupF ckDup0 1
      , run "forced rejection: later valid ordinal 2 with earlier violation at 1 -> violation False" Accept (scanState (forDup 2) 2 (walkCkHash ckDup0) 0 "" 0) terminalHash (decisionState (forDup 2) 2 False) openDupF ckDup0 4
      , run "forced rejection: exact first violation at index 1 -> violation True" Accept (scanState (forDup 1) 1 (walkCkHash ckDup0) 0 "" 0) terminalHash (decisionState (forDup 1) 1 True) openDupF ckDup0 4
      , run "empty field exhausts -> violation False" Accept (scanState (forEmp 1) 1 (walkCkHash ckEmp0) 0 "" 0) terminalHash (decisionState (forEmp 1) 1 False) openEmp ckEmp0 1
      , run "budget 0 rejected" Reject inDup0 terminalHash outDupDec openDup ckDup0 0
      , run "budget 25 (> 24) rejected" Reject inDup0 terminalHash outDupDec openDup ckDup0 25
      , run "non-first offending ordinal 2 on duplicate at 1 rejected" Reject (scanState accDup 2 (walkCkHash ckDup0) 0 "" 0) terminalHash (decisionState accDup 2 False) openDup ckDup0 4
      , run "forged checkpoint_bytes rejected" Reject inDup0 terminalHash outDupDec openDup ckDup1 4
      ]
        <> cancelCases step3Params name (some inDup0)
        <> continueSkeleton

-- Step 4 (shared with mint_declared_asset_limit/step_04) ----------------------

step04Cases :: [Case]
step04Cases =
  let name = BS.pack cat4 <> hash28 0x34
      params = step4Params threadCs
      accSub = acceptedSubject txDup.tfTxId
      forRej = forcedSubject txOrdered.tfTxId forcedKeyBytes (Just (obsReason 1))
      forVal = forcedSubject txDup.tfTxId forcedKeyBytes Nothing
      stAccViol = decisionState accSub 1 True
      stAccOrd = decisionState accSub 1 False
      stForRejOrd = decisionState forRej 1 False
      stForRejViol = decisionState forRej 1 True
      stForValViol = decisionState forVal 1 True
      mkRed tx = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]]
      run label expect st =
        let tx = finalizeBaseTx name (some st) []
         in spend params label expect tx (mkRed tx)
   in [ run "accepted + violation True finalizes" Accept stAccViol
      , run "forced rejection + violation False finalizes" Accept stForRejOrd
      , run "forced valid + violation True finalizes" Accept stForValViol
      , run "accepted + violation False refused" Reject stAccOrd
      , run "forced rejection + violation True refused" Reject stForRejViol
      ]
        <> cancelCases step4Params name (some stAccViol)
        <> finalizeChecks params name (some stAccViol) [] (\i o r -> Constr 1 [Constr 0 [I i, I o, I r]])

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "observer_order_invalid"
    [ differentialPort ledger "fraud_proofs/observer_order_invalid/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/observer_order_invalid/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/observer_order_invalid/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/observer_order_invalid/step_02.main.else" (purposeCases (step2Params threadCs))
    , differentialPort ledger "fraud_proofs/observer_order_invalid/step_03.main.spend" step03Cases
    , differentialPort ledger "fraud_proofs/observer_order_invalid/step_03.main.else" (purposeCases (step3Params threadCs))
    , differentialPort ledger "fraud_proofs/observer_order_invalid/step_04.main.spend" step04Cases
    , differentialPort ledger "fraud_proofs/observer_order_invalid/step_04.main.else" (purposeCases (step4Params threadCs))
    , differentialPort ledger "fraud_proofs/mint_declared_asset_limit/step_04.main.spend" step04Cases
    , differentialPort ledger "fraud_proofs/mint_declared_asset_limit/step_04.main.else" (purposeCases (step4Params threadCs))
    ]
