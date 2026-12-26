{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @spend_input_signer_missing@ (P025: @step_01@,
@step_01_pre_state@, and @step_02@) against the Aiken build.
-}
module Validators.FaultProofs.SpendInputSignerMissing (tests) where

import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.LedgerOutput.Model (Addr (..), Output (..), Summary (..), assembleM, encodeDesc, encodeOutput)
import Kernels.NativeTxSupport (blake)
import Midgard.Env (Env (..), preprodTesting)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (bytes, cancelCases, continueCases, none, purposeCases, some, stepDatum)
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 23]

spendReason :: Integer -> Data
spendReason idx = Constr 23 [I idx]

wrongReason :: Data
wrongReason = Constr 29 [I 0]

credA, credB :: ByteString
credA = hash28 0x30
credB = hash28 0x31

txBase :: TxFixture
txBase = mkTxFixture baseBody

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7e

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x74), I 17]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

pendingState :: Data -> Integer -> ByteString -> Data
pendingState subject idx wsHash = Constr 0 [subject, I idx, B wsHash]

stagedPreState :: Data -> Integer -> ByteString -> Integer -> Data
stagedPreState subject idx wsHash stepIdx = Constr 1 [subject, I idx, B wsHash, I stepIdx]

boundState :: Data -> Integer -> ByteString -> ByteString -> Data
boundState subject idx priorRoot wsHash = Constr 0 [subject, I idx, B priorRoot, B wsHash]

nibAt :: ByteString -> Int -> Int
nibAt bs i =
  let b = fromIntegral (BS.index bs (i `div` 2))
   in if even i then b `div` 16 else b `mod` 16

merkle16Branch :: Int -> ByteString -> ByteString -> ByteString
merkle16Branch nibble node neighbors =
  let s8 = BS.take 32 neighbors
      s4 = BS.take 32 (BS.drop 32 neighbors)
      s2 = BS.take 32 (BS.drop 64 neighbors)
      s1 = BS.take 32 (BS.drop 96 neighbors)
      comb a b = blake (a <> b)
      side b n s = if b then comb s n else comb n s
      pair = side (testBit nibble 0) node s1
      four = side (testBit nibble 1) pair s2
      eight = side (testBit nibble 2) four s4
   in side (testBit nibble 3) eight s8

depth64BranchRoot :: Data -> Data -> ByteString
depth64BranchRoot k v =
  let path = blake (serialise k)
      vh = blake (serialise v)
      neighs = [bytes 128 (fromIntegral (0x10 + i)) | i <- [0 :: Int .. 63]]
      leafH = blake ("\xff" <> vh)
   in foldr (\(i, n) acc -> blake (merkle16Branch (nibAt path i) acc n)) leafH (zip [0 .. 63] neighs)

scanState :: Data -> ByteString -> ByteString -> Data
scanState subject wsHash cred = Constr 0 [subject, B wsHash, B cred, B ""]

directVerdictState :: Data -> Data
directVerdictState subject = Constr 0 [subject, boolD False, boolD False]

-- Build canonical LedgerOutputCommitmentV1 descriptor CBOR and single-leaf MPF root
priorMaterial :: Bool -> ByteString -> (ByteString, ByteString)
priorMaterial isScript cred =
  let out = Output (Addr False 0 (isScript, cred) Nothing) 2_000_000 [] Nothing Nothing
      outCbor = encodeOutput out
      zeroSum = Summary (bytes 32 0x00) 0 0
      desc = case assembleM 0 out outCbor zeroSum zeroSum zeroSum of
        Just (Just d) -> d
        _ -> error "SpendInputSignerMissing: assembleM failed"
      descCbor = maybe (error "SpendInputSignerMissing: encodeDesc failed") id (encodeDesc desc)
      inKey = inputItem (bytes 32 0x11) 0
      root = singleLeafRoot inKey descCbor
   in (descCbor, root)

preStateParams :: CurrencySymbol -> [Data]
preStateParams thread = [B nextHash, B (symbolBytes thread)]

step2Params :: CurrencySymbol -> [Data]
step2Params thread = [B scanHash, B terminalHash, B (symbolBytes thread), B fpPolicy]

phasPurposeLocal, chunkPurposeLocal :: ScriptPurpose
phasPurposeLocal = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash)))
chunkPurposeLocal = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash)))

chunkCredLocal :: Credential
chunkCredLocal = ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      accSt idx = pendingState (acceptedSubject txBase.tfTxId) idx txBase.tfWitnessSetHash
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc txBase txPhasRoot none (accSt 0)
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txBase txPhasRoot none (accSt 0)
      (txNeg, inclNeg) = acceptedBlockTx cat4 hdrAcc txBase txPhasRoot none (accSt (-1))
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txBase Nothing)
      (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txBase (Just (spendReason 1)))
      (fRootWR, fMemWR) = forcedMembership forcedKey (forcedLeaf txBase (Just wrongReason))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFR = headerDataFor emptyRoot 0 fRootR 1 10 44 155_381
      hdrFWR = headerDataFor emptyRoot 0 fRootWR 1 10 44 155_381
      (txFV, srcFV) = forcedContinueTx cat4 hdrFV fMemV none (pendingState (forcedSubject txBase.tfTxId forcedKeyBytes Nothing) 0 txBase.tfWitnessSetHash)
      (txFR, srcFR) = forcedContinueTx cat4 hdrFR fMemR none (pendingState (forcedSubject txBase.tfTxId forcedKeyBytes (Just (spendReason 1))) 1 txBase.tfWitnessSetHash)
      (txFRBadIdx, _) = forcedContinueTx cat4 hdrFR fMemR none (pendingState (forcedSubject txBase.tfTxId forcedKeyBytes (Just (spendReason 1))) 0 txBase.tfWitnessSetHash)
      (txFWR, srcFWR) = forcedContinueTx cat4 hdrFWR fMemWR none (pendingState (forcedSubject txBase.tfTxId forcedKeyBytes (Just wrongReason)) 0 txBase.tfWitnessSetHash)
      contRed s idx = Constr 1 [Constr 0 [s, I idx]]
      nameAcc = threadNameFor cat4 hdrAcc
      continueSkeleton =
        continueCases "continue" (step1Params threadCs) threadCs nameAcc txDirect (acceptedContinueRed txBase txPhasRoot (\s -> contRed s 0))
   in [ spend (step1Params threadCs) "AcceptedSource: direct phas input_index 0" Accept txDirect (contRed (acceptedSourceArg inclDirect) 0)
      , spend (step1Params threadCs) "AcceptedSource: published-chunk input_index 0" Accept txChunk (contRed (acceptedSourceArg inclChunk) 0)
      , spend (step1Params threadCs) "AcceptedSource: negative input_index -1 binds" Accept txNeg (contRed (acceptedSourceArg inclNeg) (-1))
      , spend (step1Params threadCs) "ForcedSource: valid leaf" Accept txFV (contRed srcFV 0)
      , spend (step1Params threadCs) "ForcedSource: rejected leaf matching SpendInputSignerMissing 1" Accept txFR (contRed srcFR 1)
      , spend (step1Params threadCs) "ForcedSource: mismatched input_index 0 vs reason 1 rejected" Reject txFRBadIdx (contRed srcFR 0)
      , spend (step1Params threadCs) "ForcedSource: wrong rejection reason rejected" Reject txFWR (contRed srcFWR 0)
      ]
        <> cancelCases step1Params nameAcc none
        <> continueSkeleton

step01PreStateCases :: [Case]
step01PreStateCases =
  let priorRoot = bytes 32 0xaa
      postRoot = bytes 32 0xbb
      evKeyAcc = Constr 2 [B txBase.tfTxId] -- L2TransactionEventKey
      evValAcc = Constr 0 [I 0, Constr 2 []] -- EventToStepValue { step_index: 0, phase: L2Transaction }
      stepValAcc = Constr 0 [I 1, I 0, evKeyAcc, Constr 2 [], B priorRoot, B postRoot, I 0, I 0]
      evPhas = singleLeafRoot (serialise evKeyAcc) (serialise evValAcc)
      stepPhas = singleLeafRoot (serialise (I 0)) (serialise stepValAcc)
      evCounted = countedRoot 5 evPhas 1
      stepCounted = countedRoot 4 stepPhas 1
      hdr =
        Constr
          0
          [ B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B stepCounted -- 6 transition_trace_root
          , B evCounted -- 7 event_to_step_root
          , B emptyRoot
          , I 0
          , I 0
          , I 0
          , I 0
          , I 1 -- 13 total_event_count
          , I 1 -- 14 transition_step_count
          , I 0
          , I 1_000
          , I 2_000
          , I 10
          , I 0
          , I 44
          , I 155_381
          , I 0
          , B (hash28 0x00)
          , B (hash28 0x01)
          , I 1
          ]
      evMem = Constr 0 [Constr 5 [], B evCounted, B evPhas, I 1, evKeyAcc, evValAcc, List []]
      stMem = Constr 0 [Constr 4 [], B stepCounted, B stepPhas, I 1, I 0, stepValAcc, List []]
      name = threadNameFor cat4 hdr
      accSub = acceptedSubject txBase.tfTxId
      inSt = pendingState accSub 0 txBase.tfWitnessSetHash
      outSt = boundState accSub 0 priorRoot txBase.tfWitnessSetHash
      params = preStateParams threadCs
      mkTx inpSt outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inpSt))]
          , outputs = [nextOut nextHash name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed i o h e s = Constr 1 [Constr 0 [I i, I o, h, e, s]]
      goodTx = mkTx inSt outSt
      wrongRootTx = mkTx inSt (boundState accSub 0 postRoot txBase.tfWitnessSetHash)
      wrongHeader = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
      -- Depth-64 Branch MPF 2-hop self-loop (StageEvent -> FinishStep via mpf_chunked_verify)
      d64StepIdx = 42 :: Integer
      evVal64 = Constr 0 [I d64StepIdx, Constr 2 []]
      stepVal64 = Constr 0 [I 1, I d64StepIdx, evKeyAcc, Constr 2 [], B priorRoot, B postRoot, I 0, I 0]
      evPhas64 = depth64BranchRoot evKeyAcc evVal64
      stepPhas64 = depth64BranchRoot (I d64StepIdx) stepVal64
      evCounted64 = countedRoot 5 evPhas64 100
      stepCounted64 = countedRoot 4 stepPhas64 100
      hdr64 =
        Constr
          0
          [ B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B stepCounted64
          , B evCounted64
          , B emptyRoot
          , I 0
          , I 0
          , I 0
          , I 0
          , I 100
          , I 100
          , I 0
          , I 1_000
          , I 2_000
          , I 10
          , I 0
          , I 44
          , I 155_381
          , I 0
          , B (hash28 0x00)
          , B (hash28 0x01)
          , I 1
          ]
      name64 = threadNameFor cat4 hdr64
      chunkIdxs64 = [I 0, I 1, I 2, I 3]
      carriedChunk phas key val = Constr 0 [B phas, key, val, Constr 1 [Constr 0 [List chunkIdxs64]]]
      chunkClaim phas key val = Constr 0 [Constr 0 [], B phas, B (serialise key), B (blake (serialise val)), List chunkIdxs64]
      evCarried64 = carriedChunk evPhas64 evKeyAcc evVal64
      stepCarried64 = carriedChunk stepPhas64 (I d64StepIdx) stepVal64
      staged64 = stagedPreState accSub 0 txBase.tfWitnessSetHash d64StepIdx
      mkChunkTx nm target inpSt outS claim =
        emptyTx
          { inputs = [threadIn nm (stepDatum (some inpSt))]
          , outputs = [nextOut target nm (stepDatum (some outS))]
          , signatories = [prover]
          , withdrawals = [(chunkCredLocal, 0)]
          , redeemers = [(chunkPurposeLocal, claim)]
          }
      txStage64 = mkChunkTx name64 ownScript inSt staged64 (chunkClaim evPhas64 evKeyAcc evVal64)
      txFinish64 = mkChunkTx name64 nextHash staged64 outSt (chunkClaim stepPhas64 (I d64StepIdx) stepVal64)
      mkStageRed i o h e = Constr 1 [Constr 1 [I i, I o, h, e]]
      mkFinishRed i o h s = Constr 1 [Constr 2 [I i, I o, h, s]]
      -- Forced subject depth-64 2-hop self-loop
      forSub = forcedSubject txBase.tfTxId forcedKeyBytes (Just (spendReason 0))
      evKeyForc = Constr 1 [forcedKey]
      evValForc = Constr 0 [I 17, Constr 1 []]
      stepValForc = Constr 0 [I 1, I 17, evKeyForc, Constr 1 [], B priorRoot, B postRoot, I 0, I 0]
      evPhasForc = depth64BranchRoot evKeyForc evValForc
      stepPhasForc = depth64BranchRoot (I 17) stepValForc
      hdrForc64 =
        Constr
          0
          [ B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B (countedRoot 4 stepPhasForc 100)
          , B (countedRoot 5 evPhasForc 100)
          , B emptyRoot
          , I 0
          , I 0
          , I 0
          , I 0
          , I 100
          , I 100
          , I 0
          , I 1_000
          , I 2_000
          , I 10
          , I 0
          , I 44
          , I 155_381
          , I 0
          , B (hash28 0x00)
          , B (hash28 0x01)
          , I 1
          ]
      nameForc64 = threadNameFor cat4 hdrForc64
      inStForc = pendingState forSub 0 txBase.tfWitnessSetHash
      stagedForc = stagedPreState forSub 0 txBase.tfWitnessSetHash 17
      outStForc = boundState forSub 0 priorRoot txBase.tfWitnessSetHash
      txStageForc = mkChunkTx nameForc64 ownScript inStForc stagedForc (chunkClaim evPhasForc evKeyForc evValForc)
      txFinishForc = mkChunkTx nameForc64 nextHash stagedForc outStForc (chunkClaim stepPhasForc (I 17) stepValForc)
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          goodTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in mkRed i o hdr evMem stMem)
   in [ spend params "AcceptedSource: binds pre-event UTxO root" Accept goodTx (mkRed (inputAt goodTx) (outputAtAddr (scriptAddress nextHash) goodTx) hdr evMem stMem)
      , spend params "wrong header (hash mismatch vs thread name) rejected" Reject goodTx (mkRed (inputAt goodTx) (outputAtAddr (scriptAddress nextHash) goodTx) wrongHeader evMem stMem)
      , spend params "substituted output prior_root rejected" Reject wrongRootTx (mkRed (inputAt wrongRootTx) (outputAtAddr (scriptAddress nextHash) wrongRootTx) hdr evMem stMem)
      , spend params "StageEvent (depth-64 Branch MPF via mpf_chunked_verify): self-loops with Constr 1 [subject, idx, wsHash, stepIdx]" Accept txStage64 (mkStageRed 0 0 hdr64 evCarried64)
      , spend params "FinishStep (depth-64 Branch MPF via mpf_chunked_verify): advances to step_02 with prior_root" Accept txFinish64 (mkFinishRed 0 0 hdr64 stepCarried64)
      , spend params "StageEvent (ForcedSource depth-64): self-loops with stepIdx=17" Accept txStageForc (mkStageRed 0 0 hdrForc64 (carriedChunk evPhasForc evKeyForc evValForc))
      , spend params "FinishStep (ForcedSource depth-64): advances to step_02" Accept txFinishForc (mkFinishRed 0 0 hdrForc64 (carriedChunk stepPhasForc (I 17) stepValForc))
      , spend params "FinishStep from unstaged Constr 0 state rejected" Reject (mkChunkTx name64 nextHash inSt outSt (chunkClaim stepPhas64 (I d64StepIdx) stepVal64)) (mkFinishRed 0 0 hdr64 stepCarried64)
      , spend params "StageEvent from already-staged Constr 1 state rejected" Reject (mkChunkTx name64 ownScript staged64 staged64 (chunkClaim evPhas64 evKeyAcc evVal64)) (mkStageRed 0 0 hdr64 evCarried64)
      , spend params "StageEvent wrong header rejected" Reject txStage64 (mkStageRed 0 0 wrongHeader evCarried64)
      , spend params "FinishStep wrong header rejected" Reject txFinish64 (mkFinishRed 0 0 wrongHeader stepCarried64)
      , spend params "FinishStep mismatched staged stepIdx (41 vs 42) rejected" Reject (mkChunkTx name64 nextHash (stagedPreState accSub 0 txBase.tfWitnessSetHash 41) outSt (chunkClaim stepPhas64 (I d64StepIdx) stepVal64)) (mkFinishRed 0 0 hdr64 stepCarried64)
      , spend params "StageEvent advancing to step_02 instead of self-loop rejected" Reject (mkChunkTx name64 nextHash inSt staged64 (chunkClaim evPhas64 evKeyAcc evVal64)) (mkStageRed 0 0 hdr64 evCarried64)
      , spend params "StageEvent missing mpf_chunked_verify withdrawal redeemer rejected" Reject (txStage64 {withdrawals = [], redeemers = []}) (mkStageRed 0 0 hdr64 evCarried64)
      ]
        <> cancelCases preStateParams name (some inSt)
        <> continueSkeleton

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x5a
      params = step2Params threadCs
      (descPk, rootPk) = priorMaterial False credA
      (descSc, rootSc) = priorMaterial True credA
      (_, otherRoot) = priorMaterial False credB
      inKey = inputItem (bytes 32 0x11) 0
      accSub = acceptedSubject txBase.tfTxId
      forSub idx = forcedSubject txBase.tfTxId forcedKeyBytes (Just (spendReason idx))
      openNorm = bodyOpening txBase.tfCompactNormal (Constr 0 [B (head txBase.tfFields)])
      openForc = bodyOpening txBase.tfCompactForced (Constr 0 [B (head txBase.tfFields)])
      memArg = Constr 0 [List []]
      mkRed i o op desc = Constr 1 [Constr 0 [I i, I o, op, B desc, memArg]]
      mkTx inSt target outSt mPhas =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut target name (stepDatum (some outSt))]
          , signatories = [prover]
          , withdrawals = case mPhas of
              Nothing -> []
              Just _ -> [(ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash)), 0)]
          , redeemers = case mPhas of
              Nothing -> []
              Just (r, d) -> [(phasPurposeLocal, List [B r, B inKey, B d, List []])]
          }
      run label expect inSt target outSt mPhas op desc =
        let tx = mkTx inSt target outSt mPhas
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress target) tx) op desc)
      inAcc0 = boundState accSub 0 rootPk txBase.tfWitnessSetHash
      outScanAcc = scanState accSub txBase.tfWitnessSetHash credA
      goodTx = mkTx inAcc0 scanHash outScanAcc (Just (rootPk, descPk))
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          goodTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress scanHash) tx) in mkRed i o openNorm descPk)
   in [ run "accepted: pubkey spend input -> scan" Accept inAcc0 scanHash outScanAcc (Just (rootPk, descPk)) openNorm descPk
      , run "forced: pubkey spend input -> scan" Accept (boundState (forSub 0) 0 rootPk txBase.tfWitnessSetHash) scanHash (scanState (forSub 0) txBase.tfWitnessSetHash credA) (Just (rootPk, descPk)) openForc descPk
      , run "forced: script spend input -> terminal direct exit" Accept (boundState (forSub 0) 0 rootSc txBase.tfWitnessSetHash) terminalHash (directVerdictState (forSub 0)) (Just (rootSc, descSc)) openForc descSc
      , run "forced: out-of-range input_index 1 -> terminal direct exit" Accept (boundState (forSub 1) 1 rootPk txBase.tfWitnessSetHash) terminalHash (directVerdictState (forSub 1)) Nothing openForc ""
      , run "forced: negative input_index -1 -> terminal direct exit" Accept (boundState (forSub (-1)) (-1) rootPk txBase.tfWitnessSetHash) terminalHash (directVerdictState (forSub (-1))) Nothing openForc ""
      , run "accepted: script spend input direct exit refused" Reject (boundState accSub 0 rootSc txBase.tfWitnessSetHash) terminalHash (directVerdictState accSub) (Just (rootSc, descSc)) openNorm descSc
      , run "accepted: negative input_index direct exit refused" Reject (boundState accSub (-1) rootPk txBase.tfWitnessSetHash) terminalHash (directVerdictState accSub) Nothing openNorm ""
      , run "accepted: out-of-range input_index direct exit refused" Reject (boundState accSub 1 rootPk txBase.tfWitnessSetHash) terminalHash (directVerdictState accSub) Nothing openNorm ""
      , run "forced: pubkey input direct exit refused" Reject (boundState (forSub 0) 0 rootPk txBase.tfWitnessSetHash) terminalHash (directVerdictState (forSub 0)) (Just (rootPk, descPk)) openForc descPk
      , run "substituted descriptor credential rejected" Reject inAcc0 scanHash (scanState accSub txBase.tfWitnessSetHash credB) (Just (rootPk, descPk)) openNorm descPk
      , run "substituted prior_root rejected" Reject (boundState (forSub 0) 0 otherRoot txBase.tfWitnessSetHash) terminalHash (directVerdictState (forSub 0)) (Just (rootSc, descSc)) openForc descSc
      , run "wrong next hash (terminal instead of scan) rejected" Reject inAcc0 terminalHash outScanAcc (Just (rootPk, descPk)) openNorm descPk
      ]
        <> cancelCases step2Params name (some inAcc0)
        <> continueSkeleton

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "spend_input_signer_missing"
    [ differentialPort ledger "fraud_proofs/spend_input_signer_missing/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/spend_input_signer_missing/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/spend_input_signer_missing/step_01_pre_state.main.spend" step01PreStateCases
    , differentialPort ledger "fraud_proofs/spend_input_signer_missing/step_01_pre_state.main.else" (purposeCases (preStateParams threadCs))
    , differentialPort ledger "fraud_proofs/spend_input_signer_missing/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/spend_input_signer_missing/step_02.main.else" (purposeCases (step2Params threadCs))
    ]
