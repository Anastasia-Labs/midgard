{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @input_set_uniqueness@ (P045: @step_01@–@step_04@)
against the Aiken build.
-}
module Validators.FaultProofs.InputSetUniqueness (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (be, blake)
import Midgard.FaultProof.InputSetUniqueness (
  checkpointDomain,
  duplicateInputReasonTag,
 )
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
cat4 = [0, 0, 0, 0x2d]

-- Out-refs & CBOR checkpoint model --------------------------------------------

tidBase :: ByteString
tidBase = bytes 32 0x11

outref :: Integer -> ByteString
outref = inputItem tidBase

cborBytesHead :: Int -> ByteString
cborBytesHead n
  | n < 24 = BS.singleton (fromIntegral (0x40 + n))
  | n < 256 = BS.pack [0x58, fromIntegral n]
  | otherwise = "\x59" <> be 2 (toInteger n)

encDefBytes :: ByteString -> ByteString
encDefBytes bs = cborBytesHead (BS.length bs) <> bs

encForcedSubject :: ByteString -> ByteString -> Data -> ByteString
encForcedSubject tid srcKey reason =
  "\x86\x01\x01\x01\x58\x20" <> tid <> encDefBytes srcKey <> "\x81" <> serialise reason

dupReason :: Integer -> Integer -> Integer -> Integer -> Data
dupReason f1 i1 f2 i2 = Constr duplicateInputReasonTag [I f1, I i1, I f2, I i2]

wrongReason :: Data
wrongReason = Constr 2 [] -- EmptyInputs

boundD :: Data -> Integer -> Integer -> Integer -> Integer -> Data
boundD subj f1 i1 f2 i2 = Constr 0 [subj, I f1, I i1, I f2, I i2]

checkpointHash :: ByteString -> ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> ByteString -> ByteString -> ByteString
checkpointHash tid srcKey f1 i1 f2 i2 spendCnt refCnt spendCur refCur prevItem nextExpected =
  let r = dupReason f1 i1 f2 i2
   in blake $
        checkpointDomain
          <> encForcedSubject tid srcKey r
          <> serialise (I f1)
          <> serialise (I i1)
          <> serialise (I f2)
          <> serialise (I i2)
          <> serialise (I spendCnt)
          <> serialise (I refCnt)
          <> serialise (I spendCur)
          <> serialise (I refCur)
          <> encDefBytes prevItem
          <> encDefBytes nextExpected

scanStateD :: Data -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> ByteString -> ByteString -> Data
scanStateD subj tid srcKey f1 i1 f2 i2 spendCnt refCnt spendCur refCur prevItem nextExpected =
  Constr
    0
    [ boundD subj f1 i1 f2 i2
    , I spendCnt
    , I refCnt
    , I spendCur
    , I refCur
    , B prevItem
    , B nextExpected
    , B (checkpointHash tid srcKey f1 i1 f2 i2 spendCnt refCnt spendCur refCur prevItem nextExpected)
    ]

-- Fixtures --------------------------------------------------------------------

txDupSpend, txDupRef, txOverlap, txUnique, txUnordered, txInvalid, txInterleaved, txInterleaved40, txInterleavedDup :: TxFixture
txDupSpend = mkTxFixture baseBody {bInputs = [outref 7, outref 3, outref 7], bRefInputs = [outref 9]}
txDupRef = mkTxFixture baseBody {bInputs = [outref 4], bRefInputs = [outref 9, outref 2, outref 9]}
txOverlap = mkTxFixture baseBody {bInputs = [outref 4, outref 6], bRefInputs = [outref 8, outref 6]}
txUnique = mkTxFixture baseBody {bInputs = [outref 1, outref 3], bRefInputs = [outref 5, outref 7]}
txUnordered = mkTxFixture baseBody {bInputs = [outref 3, outref 1], bRefInputs = [outref 5]}
txInvalid = mkTxFixture txDupSpend.tfSpec {bValidityCode = 1}
txInterleaved = mkTxFixture baseBody {bInputs = [outref 5], bRefInputs = [outref 2]}
txInterleaved40 =
  mkTxFixture
    baseBody
      { bInputs = [outref (2 * i) | i <- [0 .. 39]]
      , bRefInputs = [outref (2 * i + 1) | i <- [0 .. 39]]
      }
txInterleavedDup = mkTxFixture baseBody {bInputs = [outref 2, outref 6], bRefInputs = [outref 1, outref 6, outref 8]}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7e

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x74), I 12]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

step03Hash :: ByteString
step03Hash = scanHash

-- Step 01 cases ---------------------------------------------------------------

step01Params :: CurrencySymbol -> [Data]
step01Params thread = [B nextHash, B step03Hash, B (symbolBytes thread), B hubHash]

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      accSt = Constr 0 [B txDupSpend.tfTxId]
      (txDir, inclDir) = acceptedBlockTx cat4 hdrAcc txDupSpend txPhasRoot none accSt
      (txChk, inclChk) = acceptedChunkedBlockTx cat4 hdrAcc txDupSpend txPhasRoot none accSt
      (txInv, inclInv) = acceptedBlockTx cat4 hdrAcc txInvalid txPhasRoot none (Constr 0 [B txInvalid.tfTxId])
      rDup = dupReason 0 0 0 1
      (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txUnique (Just rDup))
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txUnique Nothing)
      (fRootVDup, fMemVDup) = forcedMembership forcedKey (forcedLeaf txDupSpend Nothing)
      (fRootW, fMemW) = forcedMembership forcedKey (forcedLeaf txUnique (Just wrongReason))
      hdrFR = headerDataFor emptyRoot 0 fRootR 1 10 44 155_381
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFVDup = headerDataFor emptyRoot 0 fRootVDup 1 10 44 155_381
      hdrFW = headerDataFor emptyRoot 0 fRootW 1 10 44 155_381
      subjFR = forcedSubject txUnique.tfTxId forcedKeyBytes (Just rDup)
      outFR = Constr 0 [boundD subjFR 0 0 0 1]
      mkForcedTxTo target hdr fMem outSt =
        let name = threadNameFor cat4 hdr
            tx =
              emptyTx
                { inputs = [threadIn name (stepDatum none)]
                , outputs = [nextOut target name (stepDatum (some outSt))]
                , signatories = [prover]
                }
         in (tx, forcedSourceArg 0 0 hdr fMem)
      mkForcedTx = mkForcedTxTo step03Hash
      (txFR, srcFR) = mkForcedTx hdrFR fMemR outFR
      (txFV, srcFV) = mkForcedTx hdrFV fMemV outFR
      (txFVStep02, srcFVStep02) = mkForcedTxTo nextHash hdrFVDup fMemVDup (Constr 0 [B txDupSpend.tfTxId, I 1])
      (txFVStep02NoKind, srcFVStep02NoKind) = mkForcedTxTo nextHash hdrFVDup fMemVDup (Constr 0 [B txDupSpend.tfTxId])
      (txFW, srcFW) = mkForcedTx hdrFW fMemW outFR
      contRed s = Constr 1 [Constr 0 [s]]
      nameAcc = threadNameFor cat4 hdrAcc
   in [ spend (step01Params threadCs) "AcceptedSource: direct phas" Accept txDir (contRed (acceptedSourceArg inclDir))
      , spend (step01Params threadCs) "AcceptedSource: published-chunk" Accept txChk (contRed (acceptedSourceArg inclChk))
      , spend (step01Params threadCs) "AcceptedSource: TxIsInvalid rejected" Reject txInv (contRed (acceptedSourceArg inclInv))
      , spend (step01Params threadCs) "ForcedSource: DuplicateInput routes to step_03" Accept txFR (contRed srcFR)
      , spend (step01Params threadCs) "ForcedSource: ForcedTxValid routes to step_02 with srcKind=1" Accept txFVStep02 (contRed srcFVStep02)
      , spend (step01Params threadCs) "ForcedSource: ForcedTxValid missing srcKind=1 rejected" Reject txFVStep02NoKind (contRed srcFVStep02NoKind)
      , spend (step01Params threadCs) "ForcedSource: valid leaf to step_03 rejected" Reject txFV (contRed srcFV)
      , spend (step01Params threadCs) "ForcedSource: wrong rejection reason rejected" Reject txFW (contRed srcFW)
      ]
        <> cancelCases step01Params nameAcc none
        <> continueCases "continue" (step01Params threadCs) threadCs nameAcc txDir (acceptedContinueRed txDupSpend txPhasRoot contRed)

-- Step 02 cases ---------------------------------------------------------------

step02Cases :: [Case]
step02Cases =
  let name = threadNameFor cat4 (headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381)
      stFor tf = Constr 0 [B tf.tfTxId]
      stForcedFor tf = Constr 0 [B tf.tfTxId, I 1]
      redDupSpendWith compact tf i1 i2 inI outI mintI =
        Constr 1 [Constr 0 [I inI, I outI, I mintI, I i1, I i2, bodyOpening (compact tf) (Constr 0 [B (tf.tfFields !! 0)])]]
      redDupRefWith compact tf i1 i2 inI outI mintI =
        Constr 1 [Constr 1 [I inI, I outI, I mintI, I i1, I i2, bodyOpening (compact tf) (Constr 0 [B (tf.tfFields !! 1)])]]
      redOverlapWith compact tf si ri inI outI mintI =
        Constr 1 [Constr 2 [I inI, I outI, I mintI, I si, I ri, B (compact tf), Constr 0 [B (tf.tfFields !! 0)], Constr 0 [B (tf.tfFields !! 1)]]]
      redDupSpend = redDupSpendWith (.tfCompactNormal)
      redDupRef = redDupRefWith (.tfCompactNormal)
      redOverlap = redOverlapWith (.tfCompactNormal)
      redDupSpendForced = redDupSpendWith (.tfCompactForced)
      redDupRefForced = redDupRefWith (.tfCompactForced)
      redOverlapForced = redOverlapWith (.tfCompactForced)
      run label expect st mkRed =
        let tx = finalizeBaseTx name (some st) []
         in spend (step2FinalParams roles) label expect tx (mkRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)))
      badPreimageRed inI outI mintI =
        Constr 1 [Constr 0 [I inI, I outI, I mintI, I 0, I 1, bodyOpening txUnique.tfCompactNormal (Constr 0 [B (txDupSpend.tfFields !! 0)])]]
   in [ run "DuplicateSpendInputs: non-adjacent (0,2)" Accept (stFor txDupSpend) (redDupSpend txDupSpend 0 2)
      , run "DuplicateSpendInputs: distinct inputs rejected" Reject (stFor txUnique) (redDupSpend txUnique 0 1)
      , run "DuplicateSpendInputs: self comparison (2,2) rejected" Reject (stFor txDupSpend) (redDupSpend txDupSpend 2 2)
      , run "DuplicateSpendInputs: reversed pair (2,0) rejected" Reject (stFor txDupSpend) (redDupSpend txDupSpend 2 0)
      , run "DuplicateSpendInputs: out-of-range index rejected" Reject (stFor txDupSpend) (redDupSpend txDupSpend 0 3)
      , run "DuplicateSpendInputs: fabricated preimage rejected" Reject (stFor txUnique) badPreimageRed
      , run "DuplicateSpendInputs: foreign anchor rejected" Reject (stFor txUnique) (redDupSpend txDupSpend 0 2)
      , run "DuplicateReferenceInputs: non-adjacent (0,2)" Accept (stFor txDupRef) (redDupRef txDupRef 0 2)
      , run "DuplicateReferenceInputs: distinct rejected" Reject (stFor txUnique) (redDupRef txUnique 0 1)
      , run "SpendReferenceOverlap: matching (1,1)" Accept (stFor txOverlap) (redOverlap txOverlap 1 1)
      , run "SpendReferenceOverlap: disjoint (0,0) rejected" Reject (stFor txUnique) (redOverlap txUnique 0 0)
      , run "ForcedAccepted (srcKind=1): DuplicateSpendInputs (0,2)" Accept (stForcedFor txDupSpend) (redDupSpendForced txDupSpend 0 2)
      , run "ForcedAccepted (srcKind=1): DuplicateReferenceInputs (0,2)" Accept (stForcedFor txDupRef) (redDupRefForced txDupRef 0 2)
      , run "ForcedAccepted (srcKind=1): SpendReferenceOverlap (1,1)" Accept (stForcedFor txOverlap) (redOverlapForced txOverlap 1 1)
      , run "ForcedAccepted (srcKind=1): normal compact rejected" Reject (stForcedFor txDupSpend) (redDupSpend txDupSpend 0 2)
      , run "ForcedAccepted (srcKind=1): distinct spend inputs rejected" Reject (stForcedFor txUnique) (redDupSpendForced txUnique 0 1)
      ]
        <> finalizeChecks (step2FinalParams roles) name (some (stFor txDupSpend)) [] (redDupSpend txDupSpend 0 2)
        <> cancelCases (\thread -> step2FinalParams roles {threadPolicy = thread}) name (some (stFor txDupSpend))

-- Step 03 cases ---------------------------------------------------------------

step03Params :: CurrencySymbol -> [Data]
step03Params thread = [B terminalHash, B (symbolBytes thread), B fpPolicy]

step03Cases :: [Case]
step03Cases =
  let subj = forcedSubject txUnique.tfTxId forcedKeyBytes (Just (dupReason 0 0 0 1))
      inSt = Constr 0 [boundD subj 0 0 0 1]
      outSt = scanStateD subj txUnique.tfTxId forcedKeyBytes 0 0 0 1 2 2 0 0 "" terminalHash
      name = threadNameFor cat4 (headerDataFor emptyRoot 0 (bytes 32 0x70) 1 10 44 155_381)
      tx =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut terminalHash name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      txWrongCount =
        let badOut = scanStateD subj txUnique.tfTxId forcedKeyBytes 0 0 0 1 2 1 0 0 "" terminalHash
         in tx {outputs = [nextOut terminalHash name (stepDatum (some badOut))]}
      red i o = Constr 1 [Constr 0 [I i, I o, B txUnique.tfCompactForced, Constr 0 [B (txUnique.tfFields !! 0)], Constr 0 [B (txUnique.tfFields !! 1)]]]
      contRed edit t =
        let (i, o) = edit (inputAt t, outputAtAddr (scriptAddress terminalHash) t)
         in red i o
   in [ spend (step03Params threadCs) "authenticates spend and reference counts into initial scan state" Accept tx (red 0 0)
      , spend (step03Params threadCs) "wrong reference count rejected" Reject txWrongCount (red 0 0)
      ]
        <> cancelCases step03Params name (some inSt)
        <> continueCases "continue" (step03Params threadCs) threadCs name tx contRed

-- Step 04 cases ---------------------------------------------------------------

step04Cases :: [Case]
step04Cases =
  let name = threadNameFor cat4 (headerDataFor emptyRoot 0 (bytes 32 0x70) 1 10 44 155_381)
      subjValid = forcedSubject txUnique.tfTxId forcedKeyBytes (Just (dupReason 0 0 1 0))
      subjOob = forcedSubject txUnique.tfTxId forcedKeyBytes (Just (dupReason 0 0 1 9))
      subjSame = forcedSubject txUnique.tfTxId forcedKeyBytes (Just (dupReason 0 1 0 1))
      subjUnord = forcedSubject txUnordered.tfTxId forcedKeyBytes (Just (dupReason 0 0 0 1))
      subjInter = forcedSubject txInterleaved.tfTxId forcedKeyBytes (Just (dupReason 0 0 1 0))
      subjInter40 = forcedSubject txInterleaved40.tfTxId forcedKeyBytes (Just (dupReason 0 0 1 0))
      subjInterDup = forcedSubject txInterleavedDup.tfTxId forcedKeyBytes (Just (dupReason 0 1 1 1))
      subjBadField = forcedSubject txUnique.tfTxId forcedKeyBytes (Just (dupReason 0 0 2 0))

      st0 = scanStateD subjValid txUnique.tfTxId forcedKeyBytes 0 0 1 0 2 2 0 0 "" ownScript
      stBadField0 = scanStateD subjBadField txUnique.tfTxId forcedKeyBytes 0 0 2 0 2 2 0 0 "" ownScript
      stMid = scanStateD subjValid txUnique.tfTxId forcedKeyBytes 0 0 1 0 2 2 2 0 (outref 3) ownScript
      stDone = scanStateD subjValid txUnique.tfTxId forcedKeyBytes 0 0 1 0 2 2 2 2 (outref 7) ownScript
      stOob0 = scanStateD subjOob txUnique.tfTxId forcedKeyBytes 0 0 1 9 2 2 0 0 "" ownScript
      stSame0 = scanStateD subjSame txUnique.tfTxId forcedKeyBytes 0 1 0 1 2 2 0 0 "" ownScript
      stUnord0 = scanStateD subjUnord txUnordered.tfTxId forcedKeyBytes 0 0 0 1 2 1 0 0 "" ownScript
      stUnordDone = scanStateD subjUnord txUnordered.tfTxId forcedKeyBytes 0 0 0 1 2 1 2 1 (outref 5) ownScript
      stInter0 = scanStateD subjInter txInterleaved.tfTxId forcedKeyBytes 0 0 1 0 1 1 0 0 "" ownScript
      stInterDone = scanStateD subjInter txInterleaved.tfTxId forcedKeyBytes 0 0 1 0 1 1 1 1 (outref 5) ownScript
      st40_0 = scanStateD subjInter40 txInterleaved40.tfTxId forcedKeyBytes 0 0 1 0 40 40 0 0 "" ownScript
      st40_1 = scanStateD subjInter40 txInterleaved40.tfTxId forcedKeyBytes 0 0 1 0 40 40 16 16 (outref 31) ownScript
      st40_2 = scanStateD subjInter40 txInterleaved40.tfTxId forcedKeyBytes 0 0 1 0 40 40 32 32 (outref 63) ownScript
      st40_3 = scanStateD subjInter40 txInterleaved40.tfTxId forcedKeyBytes 0 0 1 0 40 40 40 40 (outref 79) ownScript
      stDup0 = scanStateD subjInterDup txInterleavedDup.tfTxId forcedKeyBytes 0 1 1 1 2 3 0 0 "" ownScript
      stDupDone = scanStateD subjInterDup txInterleavedDup.tfTxId forcedKeyBytes 0 1 1 1 2 3 2 3 (outref 8) ownScript

      mkAdvTx inSt outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut ownScript name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      advRed tf i o =
        Constr
          1
          [ Constr
              0
              [ I i
              , I o
              , B tf.tfCompactForced
              , Constr 0 [B (tf.tfFields !! 0)]
              , Constr 0 [B (tf.tfFields !! 1)]
              ]
          ]
      advRedSwapped tf i o =
        Constr
          1
          [ Constr
              0
              [ I i
              , I o
              , B tf.tfCompactForced
              , Constr 0 [B (tf.tfFields !! 1)]
              , Constr 0 [B (tf.tfFields !! 0)]
              ]
          ]
      finRed i o m = Constr 1 [Constr 1 [I i, I o, I m]]
      itemDistRed tf f1 f2 i o m =
        Constr
          1
          [ Constr
              2
              [ I i
              , I o
              , I m
              , B tf.tfCompactForced
              , Constr 0 [B (tf.tfFields !! fromInteger f1)]
              , Constr 0 [B (tf.tfFields !! fromInteger f2)]
              ]
          ]
      runItemDist label expect st tf f1 f2 =
        let tx = finalizeBaseTx name (some st) []
         in spend (step2FinalParams roles) label expect tx (itemDistRed tf f1 f2 (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)))

      txAdvAll = mkAdvTx st0 stDone
      txAdvMid = mkAdvTx stMid stDone
      txAdvUnord = mkAdvTx stUnord0 stUnordDone
      txAdvInter = mkAdvTx stInter0 stInterDone
      txAdv40_1 = mkAdvTx st40_0 st40_1
      txAdv40_2 = mkAdvTx st40_1 st40_2
      txAdv40_3 = mkAdvTx st40_2 st40_3
      txAdvDup = mkAdvTx stDup0 stDupDone
      stBadCp =
        Constr 0 [boundD subjValid 0 0 1 0, I 2, I 2, I 0, I 0, B "", B ownScript, B (bytes 32 0xff)]
      txAdvBadCp = mkAdvTx stBadCp stDone

      runFin label expect st =
        let tx = finalizeBaseTx name (some st) []
         in spend (step2FinalParams roles) label expect tx (finRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx (Minting roles.proofPolicy)))
   in [ spend (step2FinalParams roles) "Advance: two-pointer merge over spend & ref (0,0 -> 2,2)" Accept txAdvAll (advRed txUnique 0 0)
      , spend (step2FinalParams roles) "Advance: resume after spend exhaustion (2,0 -> 2,2)" Accept txAdvMid (advRed txUnique 0 0)
      , spend (step2FinalParams roles) "Advance: interleaved spend=[B], ref=[A] (A < B)" Accept txAdvInter (advRed txInterleaved 0 0)
      , spend (step2FinalParams roles) "Advance: multi-hop interleaved 40+40 hop 1 (0,0 -> 16,16)" Accept txAdv40_1 (advRed txInterleaved40 0 0)
      , spend (step2FinalParams roles) "Advance: multi-hop interleaved 40+40 hop 2 (16,16 -> 32,32)" Accept txAdv40_2 (advRed txInterleaved40 0 0)
      , spend (step2FinalParams roles) "Advance: multi-hop interleaved 40+40 hop 3 (32,32 -> 40,40)" Accept txAdv40_3 (advRed txInterleaved40 0 0)
      , spend (step2FinalParams roles) "Advance: duplicate across interleaved sets rejected" Reject txAdvDup (advRed txInterleavedDup 0 0)
      , spend (step2FinalParams roles) "Advance: unordered spend inputs rejected" Reject txAdvUnord (advRed txUnordered 0 0)
      , spend (step2FinalParams roles) "Advance: swapped field carriages rejected" Reject txAdvAll (advRedSwapped txUnique 0 0)
      , spend (step2FinalParams roles) "Advance: no progress at terminal cursor rejected" Reject (mkAdvTx stDone stDone) (advRed txUnique 0 0)
      , spend (step2FinalParams roles) "Advance: tampered checkpoint rejected" Reject txAdvBadCp (advRed txUnique 0 0)
      , runFin "Finalize: complete scan (2,2) convicts" Accept stDone
      , runFin "Finalize: complete interleaved scan (1,1) convicts" Accept stInterDone
      , runFin "Finalize: complete 40+40 scan (40,40) convicts" Accept st40_3
      , runFin "Finalize: out-of-range claimed coordinate convicts at (0,0)" Accept stOob0
      , runFin "Finalize: identical claimed coordinates convict at (0,0)" Accept stSame0
      , runFin "Finalize: incomplete scan with valid distinct pair rejected" Reject stMid
      , runFin "Finalize: incomplete 40+40 scan (16,16) rejected" Reject st40_1
      , runFin "Finalize: tampered checkpoint rejected" Reject stBadCp
      , runItemDist "ItemDistinct: unordered spend inputs [3,1] at (0,0) vs (0,1) convicts in O(1)" Accept stUnord0 txUnordered 0 0
      , runItemDist "ItemDistinct: distinct spend(0,0) vs ref(1,0) convicts at (0,0)" Accept st0 txUnique 0 1
      , runItemDist "ItemDistinct: genuine duplicate spend(0,1) == ref(1,1) rejected" Reject stDup0 txInterleavedDup 0 1
      , runItemDist "ItemDistinct: identical coordinates (0,1) vs (0,1) rejected" Reject stSame0 txUnique 0 0
      , runItemDist "ItemDistinct: out-of-range coordinate (1,9) rejected" Reject stOob0 txUnique 0 1
      , runItemDist "ItemDistinct: invalid field index f2=2 rejected" Reject stBadField0 txUnique 0 1
      , runItemDist "ItemDistinct: tampered checkpoint rejected" Reject stBadCp txUnique 0 1
      , runItemDist "ItemDistinct: swapped carriage for f1/f2 rejected" Reject st0 txUnique 1 0
      ]
        <> finalizeChecks (step2FinalParams roles) name (some stDone) [] finRed
        <> cancelCases (\thread -> step2FinalParams roles {threadPolicy = thread}) name (some stDone)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "input_set_uniqueness"
    [ differentialPort
        ledger
        "fraud_proofs/input_set_uniqueness/step_01.main.spend"
        step01Cases
    , differentialPort
        ledger
        "fraud_proofs/input_set_uniqueness/step_01.main.else"
        (purposeCases (step01Params threadCs))
    , differentialPort
        ledger
        "fraud_proofs/input_set_uniqueness/step_02.main.spend"
        step02Cases
    , differentialPort
        ledger
        "fraud_proofs/input_set_uniqueness/step_02.main.else"
        (purposeCases (step2FinalParams roles))
    , differentialPort
        ledger
        "fraud_proofs/input_set_uniqueness/step_03.main.spend"
        step03Cases
    , differentialPort
        ledger
        "fraud_proofs/input_set_uniqueness/step_03.main.else"
        (purposeCases (step03Params threadCs))
    , differentialPort
        ledger
        "fraud_proofs/input_set_uniqueness/step_04.main.spend"
        step04Cases
    , differentialPort
        ledger
        "fraud_proofs/input_set_uniqueness/step_04.main.else"
        (purposeCases (step2FinalParams roles))
    ]
