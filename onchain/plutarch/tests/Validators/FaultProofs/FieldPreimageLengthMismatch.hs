{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @field_preimage_length_mismatch@ (P036: @step_01@,
@step_02_accepted@, @step_02_forced@, @step_03@) against the Aiken build.
-}
module Validators.FaultProofs.FieldPreimageLengthMismatch (tests) where

import Data.Bits (complement, rotateR, shiftL, shiftR, xor, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Word (Word64, Word8)
import Kernels.NativeTxSupport (blake, split)
import Midgard.FaultProof.FieldPreimageLengthMismatch (fieldPreimageLengthMismatchStep02Accepted, fieldPreimageLengthMismatchStep03)
import Midgard.Lib.Blake2bTrace (initialChaining256)
import Midgard.Lib.NativeTx.FieldAccess (fieldPreimageCertificateAssetName)
import Midgard.Scripts (compiled)
import Plutarch.Script (Script, serialiseScript)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated, units)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  inline,
  none,
  ownRef,
  purposeCases,
  refAt,
  roles,
  some,
  stepDatum,
  wallet,
 )
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 0x00]

lenReason :: Integer -> Data
lenReason f = Constr 0 [I f]

wrongReason :: Data
wrongReason = Constr 1 [I 0, I 0]

txHonest :: TxFixture
txHonest = mkTxFixture baseBody

-- Same body & witness set as txHonest, but declared field-0 length inflated by 1
txMismatch :: TxFixture
txMismatch =
  let lens = txHonest.tfLengthsCbor
      -- field 0 length is the first uint after 0x89; baseBody field 0 is 41 bytes (0x18 0x29) -> bump to 42 (0x18 0x2a)
      badLens = "\x89\x18\x2a" <> BS.drop 3 lens
      badNorm = serialise (Constr 0 [B txHonest.tfTxId, Constr 0 [B txHonest.tfCompactNormal, B txHonest.tfWitnessSetCbor, B badLens]])
   in txHonest {tfLengthsCbor = badLens, tfNormalSource = badNorm}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7e

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x74), I 36]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

boundSourceState :: Data -> ByteString -> Data
boundSourceState subject src = Constr 0 [subject, B src]

pendingForcedState :: Data
pendingForcedState = Constr 1 []

step03State :: Data -> Integer -> Integer -> Integer -> Data
step03State subject f decl act = Constr 0 [subject, I f, I decl, I act]

bodyClaim :: Integer -> ByteString -> Data
bodyClaim f pre = Constr 0 [I f, Constr 0 [B pre]]

witnessClaim :: Integer -> Data -> ByteString -> Data
witnessClaim f ws pre = Constr 1 [I f, ws, Constr 0 [B pre]]

step01Params :: CurrencySymbol -> [Data]
step01Params thread = [B nextHash, B scanHash, B (symbolBytes thread), B hubHash]

step02Params :: CurrencySymbol -> [Data]
step02Params thread = [B terminalHash, B (symbolBytes thread), B fpPolicy]

step03Params :: CurrencySymbol -> [Data]
step03Params thread = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes thread)]

-- Step 1 ----------------------------------------------------------------------

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      accOut = boundSourceState (acceptedSubject txMismatch.tfTxId) txMismatch.tfNormalSource
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc txMismatch txPhasRoot none accOut
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txMismatch txPhasRoot none accOut
      dummyClaim = bodyClaim 0 (head txMismatch.tfFields)
      name = threadNameFor cat4 hdrAcc
      params = step01Params threadCs
      txRecForced =
        emptyTx
          { inputs = [threadIn name (stepDatum none)]
          , outputs = [nextOut scanHash name (stepDatum (some pendingForcedState))]
          , signatories = [prover]
          }
      txPriorSome =
        emptyTx
          { inputs = [threadIn name (stepDatum (some pendingForcedState))]
          , outputs = [nextOut scanHash name (stepDatum (some pendingForcedState))]
          , signatories = [prover]
          }
      mkBindRed incl = Constr 1 [Constr 0 [incl, dummyClaim]]
      mkRecRed i o = Constr 1 [Constr 1 [I i, I o]]
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          txDirect
          ( \edit tx ->
              let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
                  incl =
                    Constr
                      0
                      [ Constr
                          0
                          [ I i
                          , I o
                          , I (refAtIdx tx hubRef)
                          , I (refAtIdx tx blockRef)
                          , B txMismatch.tfTxId
                          , B txMismatch.tfNormalSource
                          , B txPhasRoot
                          , List []
                          ]
                      ]
               in mkBindRed incl
          )
   in [ spend params "BindAccepted: direct phas" Accept txDirect (mkBindRed inclDirect)
      , spend params "BindAccepted: published-chunk" Accept txChunk (mkBindRed inclChunk)
      , spend params "RecordForced: routes PendingForced to forced step 2" Accept txRecForced (mkRecRed (inputAt txRecForced) (outputAtAddr (scriptAddress scanHash) txRecForced))
      , spend params "RecordForced: non-None prior state rejected" Reject txPriorSome (mkRecRed (inputAt txPriorSome) (outputAtAddr (scriptAddress scanHash) txPriorSome))
      ]
        <> cancelCases step01Params name none
        <> continueSkeleton

-- Step 2 Accepted -------------------------------------------------------------

step02AcceptedCases :: [Case]
step02AcceptedCases =
  let name = BS.pack cat4 <> hash28 0x37
      params = step02Params threadCs
      accSub = acceptedSubject txMismatch.tfTxId
      inSt = boundSourceState accSub txMismatch.tfNormalSource
      f0Len = toInteger (BS.length (head txMismatch.tfFields))
      f7Len = toInteger (BS.length (txMismatch.tfFields !! 7))
      outBody = step03State accSub 0 (f0Len + 1) f0Len
      outWit = step03State accSub 7 f7Len f7Len
      cBody0 = bodyClaim 0 (head txMismatch.tfFields)
      cWit7 = witnessClaim 7 txMismatch.tfWitnessSetData (txMismatch.tfFields !! 7)
      cWrongHalf = bodyClaim 7 (txMismatch.tfFields !! 7)
      mkTx inp out =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inp))]
          , outputs = [nextOut terminalHash name (stepDatum (some out))]
          , signatories = [prover]
          }
      mkRed i o cl = Constr 1 [Constr 0 [I i, I o, cl]]
      goodTx = mkTx inSt outBody
      witTx = mkTx inSt outWit
      pendingTx = mkTx pendingForcedState outBody
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          goodTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress terminalHash) tx) in mkRed i o cBody0)
   in [ spend params "body field 0 mismatch authenticated" Accept goodTx (mkRed (inputAt goodTx) (outputAtAddr (scriptAddress terminalHash) goodTx) cBody0)
      , spend params "witness field 7 lengths authenticated" Accept witTx (mkRed (inputAt witTx) (outputAtAddr (scriptAddress terminalHash) witTx) cWit7)
      , spend params "BodyFieldClaim for field 7 rejected" Reject witTx (mkRed (inputAt witTx) (outputAtAddr (scriptAddress terminalHash) witTx) cWrongHalf)
      , spend params "PendingForced state rejected on accepted step" Reject pendingTx (mkRed (inputAt pendingTx) (outputAtAddr (scriptAddress terminalHash) pendingTx) cBody0)
      , spend params "non-AuthenticateAccepted redeemer arm rejected" Reject goodTx (Constr 1 [Constr 1 [I 0, I 0, I 0, I 0, cBody0]])
      ]
        <> cancelCases step02Params name (some inSt)
        <> continueSkeleton

-- Step 2 Forced ---------------------------------------------------------------

step02ForcedCases :: [Case]
step02ForcedCases =
  let params = step02Params threadCs
      f0Len = toInteger (BS.length (head txHonest.tfFields))
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txMismatch Nothing)
      (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txHonest (Just (lenReason 0)))
      (fRootOodHigh, fMemOodHigh) = forcedMembership forcedKey (forcedLeaf txHonest (Just (lenReason 9)))
      (fRootOodNeg, fMemOodNeg) = forcedMembership forcedKey (forcedLeaf txHonest (Just (lenReason (-1))))
      (fRootWR, fMemWR) = forcedMembership forcedKey (forcedLeaf txHonest (Just wrongReason))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFR = headerDataFor emptyRoot 0 fRootR 1 10 44 155_381
      hdrOodHigh = headerDataFor emptyRoot 0 fRootOodHigh 1 10 44 155_381
      hdrOodNeg = headerDataFor emptyRoot 0 fRootOodNeg 1 10 44 155_381
      hdrWR = headerDataFor emptyRoot 0 fRootWR 1 10 44 155_381
      cBody0 = bodyClaim 0 (head txHonest.tfFields)
      mkTx hdr out =
        let nm = threadNameFor cat4 hdr
         in emptyTx
              { inputs = [threadIn nm (stepDatum (some pendingForcedState))]
              , outputs = [nextOut terminalHash nm (stepDatum (some out))]
              , signatories = [prover]
              }
      mkAuthRed i o hdr mem cl = Constr 1 [Constr 1 [I i, I o, hdr, mem, cl]]
      mkOodRed i o hdr mem = Constr 1 [Constr 2 [I i, I o, hdr, mem]]
      subFV = forcedSubject txMismatch.tfTxId forcedKeyBytes Nothing
      subFR = forcedSubject txHonest.tfTxId forcedKeyBytes (Just (lenReason 0))
      subOodHigh = forcedSubject txHonest.tfTxId forcedKeyBytes (Just (lenReason 9))
      subOodNeg = forcedSubject txHonest.tfTxId forcedKeyBytes (Just (lenReason (-1)))
      subWR = forcedSubject txHonest.tfTxId forcedKeyBytes (Just wrongReason)
      txFV = mkTx hdrFV (step03State subFV 0 (f0Len + 1) f0Len)
      txFR = mkTx hdrFR (step03State subFR 0 f0Len f0Len)
      txOodHigh = mkTx hdrOodHigh (step03State subOodHigh 9 0 0)
      txOodNeg = mkTx hdrOodNeg (step03State subOodNeg (-1) 0 0)
      txWR = mkTx hdrWR (step03State subWR 0 f0Len f0Len)
      txOodInDom = mkTx hdrFR (step03State subFR 0 0 0)
      nameFR = threadNameFor cat4 hdrFR
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          nameFR
          txFR
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress terminalHash) tx) in mkAuthRed i o hdrFR fMemR cBody0)
   in [ spend params "AuthenticateForced: valid leaf mismatch" Accept txFV (mkAuthRed (inputAt txFV) (outputAtAddr (scriptAddress terminalHash) txFV) hdrFV fMemV cBody0)
      , spend params "AuthenticateForced: rejected leaf matching field 0" Accept txFR (mkAuthRed (inputAt txFR) (outputAtAddr (scriptAddress terminalHash) txFR) hdrFR fMemR cBody0)
      , spend params "AuthenticateForcedOutOfDomain: field 9" Accept txOodHigh (mkOodRed (inputAt txOodHigh) (outputAtAddr (scriptAddress terminalHash) txOodHigh) hdrOodHigh fMemOodHigh)
      , spend params "AuthenticateForcedOutOfDomain: field -1" Accept txOodNeg (mkOodRed (inputAt txOodNeg) (outputAtAddr (scriptAddress terminalHash) txOodNeg) hdrOodNeg fMemOodNeg)
      , spend params "AuthenticateForced: wrong rejection reason refused" Reject txWR (mkAuthRed (inputAt txWR) (outputAtAddr (scriptAddress terminalHash) txWR) hdrWR fMemWR cBody0)
      , spend params "AuthenticateForcedOutOfDomain: in-domain field 0 refused" Reject txOodInDom (mkOodRed (inputAt txOodInDom) (outputAtAddr (scriptAddress terminalHash) txOodInDom) hdrFR fMemR)
      , spend params "AuthenticateAccepted arm rejected on forced step" Reject txFR (Constr 1 [Constr 0 [I 0, I 0, cBody0]])
      ]
        <> cancelCases step02Params nameFR (some pendingForcedState)
        <> continueSkeleton

-- Step 3 ----------------------------------------------------------------------

step03Cases :: [Case]
step03Cases =
  let name = BS.pack cat4 <> hash28 0x38
      params = step03Params threadCs
      accSub = acceptedSubject txMismatch.tfTxId
      forRej = forcedSubject txHonest.tfTxId forcedKeyBytes (Just (lenReason 0))
      forOod = forcedSubject txHonest.tfTxId forcedKeyBytes (Just (lenReason 9))
      forVal = forcedSubject txMismatch.tfTxId forcedKeyBytes Nothing
      stAccBad = step03State accSub 0 42 41
      stAccEq = step03State accSub 0 41 41
      stForRejEq = step03State forRej 0 41 41
      stForRejBad = step03State forRej 0 42 41
      stForOod = step03State forOod 9 0 0
      stForValBad = step03State forVal 0 42 41
      stNegDecl = step03State accSub 0 (-1) 41
      mkRed tx = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]]
      run label expect st =
        let tx = finalizeBaseTx name (some st) []
         in spend params label expect tx (mkRed tx)
   in [ run "accepted + declared /= actual finalizes" Accept stAccBad
      , run "forced rejection + declared == actual finalizes" Accept stForRejEq
      , run "forced rejection + out-of-domain field 9 finalizes" Accept stForOod
      , run "forced valid + declared /= actual finalizes" Accept stForValBad
      , run "accepted + declared == actual refused" Reject stAccEq
      , run "forced rejection + declared /= actual refused" Reject stForRejBad
      , run "negative declared_length refused" Reject stNegDecl
      ]
        <> cancelCases step03Params name (some stAccBad)
        <> finalizeChecks params name (some stAccBad) [] (\i o r -> Constr 1 [Constr 0 [I i, I o, I r]])

-- Phase 6 Item 5c (> 32,768 B Tier-3 certified & Blake2b-256 multi-hop) -------

blake2bIv :: [Word64]
blake2bIv =
  [ 0x6a09e667f3bcc908
  , 0xbb67ae8584caa73b
  , 0x3c6ef372fe94f82b
  , 0xa54ff53a5f1d36f1
  , 0x510e527fade682d1
  , 0x9b05688c2b3e6c1f
  , 0x1f83d9abfb41bd6b
  , 0x5be0cd19137e2179
  ]

blake2bSigma :: [[Int]]
blake2bSigma =
  [ [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]
  , [14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3]
  , [11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4]
  , [7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8]
  , [9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13]
  , [2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9]
  , [12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11]
  , [13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10]
  , [6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5]
  , [10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0]
  ]

getW64LE :: ByteString -> Int -> Word64
getW64LE bs off = foldr (\i acc -> (acc `shiftL` 8) .|. fromIntegral (BS.index bs (off + i))) 0 [0 .. 7]

putW64LE :: Word64 -> ByteString
putW64LE w = BS.pack [fromIntegral (w `shiftR` (8 * i)) | i <- [0 .. 7]]

gMix :: Word64 -> Word64 -> Word64 -> Word64 -> Word64 -> Word64 -> (Word64, Word64, Word64, Word64)
gMix a b c d x y =
  let a1 = a + b + x
      d1 = rotateR (d `xor` a1) 32
      c1 = c + d1
      b1 = rotateR (b `xor` c1) 24
      a2 = a1 + b1 + y
      d2 = rotateR (d1 `xor` a2) 16
      c2 = c1 + d2
      b2 = rotateR (b1 `xor` c2) 63
   in (a2, b2, c2, d2)

compressBlock :: ByteString -> ByteString -> Integer -> Bool -> ByteString
compressBlock cv block compressed isFinal =
  let h = [getW64LE cv (8 * i) | i <- [0 .. 7]]
      m = [getW64LE block (8 * i) | i <- [0 .. 15]]
      tLo = fromIntegral compressed :: Word64
      tHi = fromIntegral (compressed `shiftR` 64) :: Word64
      vInit =
        ( h !! 0, h !! 1, h !! 2, h !! 3
        , h !! 4, h !! 5, h !! 6, h !! 7
        , blake2bIv !! 0, blake2bIv !! 1, blake2bIv !! 2, blake2bIv !! 3
        , (blake2bIv !! 4) `xor` tLo
        , (blake2bIv !! 5) `xor` tHi
        , if isFinal then complement (blake2bIv !! 6) else blake2bIv !! 6
        , blake2bIv !! 7
        )
      stepRound (v0, v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15) r =
        let s = blake2bSigma !! (r `mod` 10)
            mi i = m !! (s !! i)
            (a0, b0, c0, d0) = gMix v0 v4 v8 v12 (mi 0) (mi 1)
            (a1, b1, c1, d1) = gMix v1 v5 v9 v13 (mi 2) (mi 3)
            (a2, b2, c2, d2) = gMix v2 v6 v10 v14 (mi 4) (mi 5)
            (a3, b3, c3, d3) = gMix v3 v7 v11 v15 (mi 6) (mi 7)
            (e0, f5, g10, h15) = gMix a0 b1 c2 d3 (mi 8) (mi 9)
            (e1, f6, g11, h12) = gMix a1 b2 c3 d0 (mi 10) (mi 11)
            (e2, f7, g8, h13) = gMix a2 b3 c0 d1 (mi 12) (mi 13)
            (e3, f4, g9, h14) = gMix a3 b0 c1 d2 (mi 14) (mi 15)
         in (e0, e1, e2, e3, f4, f5, f6, f7, g8, g9, g10, g11, h12, h13, h14, h15)
      (w0, w1, w2, w3, w4, w5, w6, w7, w8, w9, w10, w11, w12, w13, w14, w15) =
        foldl stepRound vInit [0 .. 11]
      ws = [w0, w1, w2, w3, w4, w5, w6, w7]
      wsHi = [w8, w9, w10, w11, w12, w13, w14, w15]
   in mconcat [putW64LE (hi `xor` lo `xor` hiW) | (hi, lo, hiW) <- zip3 h ws wsHi]

advanceBlake2b256 :: ByteString -> Integer -> Integer -> ByteString -> (ByteString, Integer)
advanceBlake2b256 cv0 cur0 totalLen batch = go 0 cur0 cv0
  where
    batchLen = BS.length batch
    go off cur cv
      | off == batchLen = (cv, cur)
      | cur + 128 < totalLen =
          let blk = BS.take 128 (BS.drop off batch)
              cv' = compressBlock cv blk (cur + 128) False
           in go (off + 128) (cur + 128) cv'
      | otherwise =
          let remBs = BS.drop off batch
              padded = remBs <> BS.replicate (128 - BS.length remBs) 0
              cv' = compressBlock cv padded totalLen True
           in (cv', totalLen)

smallCborUint :: Integer -> ByteString
smallCborUint n
  | n < 24 = BS.singleton (fromInteger n)
  | n < 256 = BS.pack [0x18, fromInteger n]
  | otherwise = error "smallCborUint expects 0..255"

-- | Builds a canonical normal-source leaf whose field @fIdx@ commits to
-- @blake payload@ while declaring @declLen@ in @field_preimage_lengths@.
mkOversizedSource :: Integer -> ByteString -> Integer -> (ByteString, ByteString, Data, ByteString)
mkOversizedSource fIdx payload declLen =
  let comm = blake payload
      h i = if i == fIdx then comm else blake (txHonest.tfFields !! fromInteger i)
      bodyCbor =
        "\x8c"
          <> h32 (h 0) <> h32 (h 1) <> h32 (h 2)
          <> "\x18\xc8\x20\x20"
          <> h32 (h 3) <> h32 (h 4) <> h32 (h 5)
          <> h32 emptySih <> h32 (bytes 32 0x00)
          <> "\x00"
      tid = blake ("MidgardNativeTxBodyV1\x01" <> bodyCbor)
      wsCbor = "\x83" <> h32 (h 7) <> h32 (h 6) <> h32 (h 8)
      wsData = Constr 0 [B (h 7), B (h 6), B (h 8)]
      wsHash = blake wsCbor
      compactNormal = "\x84\x01" <> bodyCbor <> h32 wsHash <> "\x00"
      lensCbor = "\x89" <> mconcat [if i == fIdx then smallCborUint declLen else "\x00" | i <- [0 .. 8]]
      src = serialise (Constr 0 [B tid, Constr 0 [B compactNormal, B wsCbor, B lensCbor]])
   in (tid, src, wsData, comm)

assertBudgetAccept :: Script -> [Data] -> Tx -> Data -> IO ()
assertBudgetAccept script params tx redeemer = do
  let ctx = spendingContext tx {redeemers = (Spending ownRef, redeemer) : tx.redeemers} ownRef
  case evaluated script (params <> [toData ctx]) of
    (Just _, ExBudget cpu mem) -> do
      assertBool ("CPU " <> show (units cpu) <> " exceeds L1 10B cap") (units cpu < 10_000_000_000)
      assertBool ("MEM " <> show (units mem) <> " exceeds L1 14M cap") (units mem < 14_000_000)
      assertBool "redeemer fits well under 16 KB L1 tx cap" (BS.length (serialise redeemer) < 14_000)
    (Nothing, _) -> assertFailure "expected Plutarch script to accept"

assertBudgetReject :: Script -> [Data] -> Tx -> Data -> IO ()
assertBudgetReject script params tx redeemer = do
  let ctx = spendingContext tx {redeemers = (Spending ownRef, redeemer) : tx.redeemers} ownRef
  case evaluated script (params <> [toData ctx]) of
    (Nothing, _) -> pure ()
    (Just _, _) -> assertFailure "expected Plutarch script to reject"

phase6OversizedTests :: TestTree
phase6OversizedTests =
  testGroup
    "Phase 6 Item 5c (> 32,768 B certified & Blake2b-256 multi-hop)"
    [ testCase "compiled step_02_accepted size stays well under Aiken 10,154 B" $ do
        let sz = SBS.length (serialiseScript step2Script)
        assertBool ("step_02_accepted compiled size " <> show sz <> " >= 10,154 B") (sz < 10_154)
    , testCase "step_03 accepts actual_length > 32,768 when declared /= actual and rejects equal" $ do
        let accSub = acceptedSubject txMismatch.tfTxId
            mkFinalize st =
              let tx = finalizeBaseTx nm3 (some st) []
                  red = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]]
               in (tx, red)
        uncurry (assertBudgetAccept step3Script params3) (mkFinalize (step03State accSub 0 41 32_769))
        uncurry (assertBudgetAccept step3Script params3) (mkFinalize (step03State accSub 2 40 65_536))
        uncurry (assertBudgetReject step3Script params3) (mkFinalize (step03State accSub 0 32_769 32_769))
    , testCase "step_02_accepted Arm 0 -> step_03: Tier-3 certified 32,769 B body field 2 & witness field 7" $ do
        let payload = BS.pack (take 32_769 (cycle [0x42, 0x99, 0x17, 0xe1]))
            runCertified fIdx declLen = do
              let (tid, src, wsData, comm) = mkOversizedSource fIdx payload declLen
                  sub = acceptedSubject tid
                  chunks = split payload
                  certRef = refAt 0x47 0
                  cRefs = [refAt 0x48 n | (n, _) <- zip [0 ..] chunks]
                  certDat =
                    Constr
                      0
                      [ B (hash28 0x66)
                      , B tid
                      , I fIdx
                      , B comm
                      , I 32_769
                      , List (B . blake <$> chunks)
                      ]
                  certRefIn =
                    TxInInfo
                      certRef
                      (TxOut (scriptAddress fpPolicy) (value 2_000_000 [(cs fpPolicy, tn fieldPreimageCertificateAssetName, 1)]) (inline certDat) Nothing)
                  chunkRefIns = zipWith (\r c -> TxInInfo r (TxOut wallet (adaValue 2_000_000) (inline (B c)) Nothing)) cRefs chunks
                  outSt = step03State sub fIdx declLen 32_769
                  tx2 =
                    emptyTx
                      { inputs = [threadIn nm2 (stepDatum (some (boundSourceState sub src)))]
                      , referenceInputs = certRefIn : chunkRefIns
                      , outputs = [nextOut terminalHash nm2 (stepDatum (some outSt))]
                      , signatories = [prover]
                      }
                  carriage = Constr 2 [I (refAtIdx tx2 certRef), List (I . refAtIdx tx2 <$> cRefs)]
                  claim = if fIdx < 6 then Constr 0 [I fIdx, carriage] else Constr 1 [I fIdx, wsData, carriage]
                  red2 = Constr 1 [Constr 0 [I (inputAt tx2), I (outputAtAddr (scriptAddress terminalHash) tx2), claim]]
              assertBudgetAccept step2Script params2 tx2 red2
              let tx3 = finalizeBaseTx nm2 (some outSt) []
                  red3 = Constr 1 [Constr 0 [I (inputAt tx3), I (outputAtAddr roles.proofAddress tx3), I (redeemerAt tx3 (Minting roles.proofPolicy))]]
              assertBudgetAccept step3Script params3 tx3 red3
        runCertified 2 40
        runCertified 7 103
    , testCase "step_02_accepted Arm 1 -> step_03: 65,536 B body field 2 multi-hop Blake2b-256 trace" $ do
        let payload64k = BS.pack (take 65_536 (cycle [0x01, 0x23, 0x45, 0x67, 0x89, 0xab, 0xcd]))
            (tid, src, _, comm) = mkOversizedSource 2 payload64k 40
            sub = acceptedSubject tid
            (cv1, cur1) = advanceBlake2b256 initialChaining256 0 65_536 (BS.take 128 payload64k)
            (cvMid0, curMid0) = advanceBlake2b256 initialChaining256 0 65_536 (BS.take 32_768 payload64k)
            (cvMid1, curMid1) = advanceBlake2b256 cvMid0 curMid0 65_536 (BS.take 256 (BS.drop 32_768 payload64k))
            (cvPreEnd, curPreEnd) = advanceBlake2b256 cvMid1 curMid1 65_536 (BS.take (65_408 - 33_024) (BS.drop 33_024 payload64k))
            (cvEnd, curEnd) = advanceBlake2b256 cvPreEnd curPreEnd 65_536 (BS.drop 65_408 payload64k)
        assertEqual "ref Blake2b-256 matches Builtins.blake2b_256 on 65,536 B" comm (BS.take 32 cvEnd)
        assertEqual "final cursor" 65_536 curEnd
        -- Hop 1: Start (0 -> 128)
        let st1 = Constr 2 [sub, I 2, I 40, B comm, B cv1, I cur1, I 65_536]
            txStart =
              emptyTx
                { inputs = [threadIn nm2 (stepDatum (some (boundSourceState sub src)))]
                , outputs = [nextOut ownScript nm2 (stepDatum (some st1))]
                , signatories = [prover]
                }
            redStart = Constr 1 [Constr 1 [I 0, I 0, I 2, I 65_536, B (BS.take 128 payload64k)]]
        assertBudgetAccept step2Script params2 txStart redStart
        -- Mid Step (32,768 -> 33,024, 2 blocks = 256 B)
        let stMid0 = Constr 2 [sub, I 2, I 40, B comm, B cvMid0, I curMid0, I 65_536]
            stMid1 = Constr 2 [sub, I 2, I 40, B comm, B cvMid1, I curMid1, I 65_536]
            txMid =
              emptyTx
                { inputs = [threadIn nm2 (stepDatum (some stMid0))]
                , outputs = [nextOut ownScript nm2 (stepDatum (some stMid1))]
                , signatories = [prover]
                }
        assertBudgetAccept step2Script params2 txMid (Constr 1 [Constr 1 [I 0, I 0, B (BS.take 256 (BS.drop 32_768 payload64k))]])
        -- Final Step (65,408 -> 65,536 -> step_03)
        let stPreEnd = Constr 2 [sub, I 2, I 40, B comm, B cvPreEnd, I curPreEnd, I 65_536]
            outFinal = step03State sub 2 40 65_536
            txEnd =
              emptyTx
                { inputs = [threadIn nm2 (stepDatum (some stPreEnd))]
                , outputs = [nextOut terminalHash nm2 (stepDatum (some outFinal))]
                , signatories = [prover]
                }
        assertBudgetAccept step2Script params2 txEnd (Constr 1 [Constr 1 [I 0, I 0, B (BS.drop 65_408 payload64k)]])
        -- Finalize step_03
        let tx3 = finalizeBaseTx nm2 (some outFinal) []
            red3 = Constr 1 [Constr 0 [I (inputAt tx3), I (outputAtAddr roles.proofAddress tx3), I (redeemerAt tx3 (Minting roles.proofPolicy))]]
        assertBudgetAccept step3Script params3 tx3 red3
    , testCase "step_02_accepted Arm 1: 32,769 B witness field 7 (1-byte final block) -> step_03" $ do
        let payload = BS.pack (take 32_769 (cycle [0xfe, 0xdc, 0xba, 0x98, 0x76]))
            (tid, src, _, comm) = mkOversizedSource 7 payload 103
            sub = acceptedSubject tid
            (cv1, cur1) = advanceBlake2b256 initialChaining256 0 32_769 (BS.take 128 payload)
            (cvPre, curPre) = advanceBlake2b256 initialChaining256 0 32_769 (BS.take 32_768 payload)
            (cvEnd, curEnd) = advanceBlake2b256 cvPre curPre 32_769 (BS.drop 32_768 payload)
        assertEqual "ref Blake2b-256 matches Builtins.blake2b_256 on 32,769 B" comm (BS.take 32 cvEnd)
        assertEqual "final cursor" 32_769 curEnd
        let st1 = Constr 2 [sub, I 7, I 103, B comm, B cv1, I cur1, I 32_769]
            txStart =
              emptyTx
                { inputs = [threadIn nm2 (stepDatum (some (boundSourceState sub src)))]
                , outputs = [nextOut ownScript nm2 (stepDatum (some st1))]
                , signatories = [prover]
                }
        assertBudgetAccept step2Script params2 txStart (Constr 1 [Constr 1 [I 0, I 0, I 7, I 32_769, B (BS.take 128 payload)]])
        let stPre = Constr 2 [sub, I 7, I 103, B comm, B cvPre, I curPre, I 32_769]
            outFinal = step03State sub 7 103 32_769
            txEnd =
              emptyTx
                { inputs = [threadIn nm2 (stepDatum (some stPre))]
                , outputs = [nextOut terminalHash nm2 (stepDatum (some outFinal))]
                , signatories = [prover]
                }
        assertBudgetAccept step2Script params2 txEnd (Constr 1 [Constr 1 [I 0, I 0, B (BS.drop 32_768 payload)]])
    , testCase "step_02_accepted Arm 1 negatives: <= 32,768, wrong digest, unaligned batch, wrong argTag, wrong script, field 9" $ do
        let payload = BS.replicate 32_769 0x33
            (tid, src, _, comm) = mkOversizedSource 2 payload 40
            sub = acceptedSubject tid
            (cv1, cur1) = advanceBlake2b256 initialChaining256 0 32_769 (BS.take 128 payload)
            (cvPre, curPre) = advanceBlake2b256 initialChaining256 0 32_769 (BS.take 32_768 payload)
            stPre = Constr 2 [sub, I 2, I 40, B comm, B cvPre, I curPre, I 32_769]
            txStartAtCap =
              emptyTx
                { inputs = [threadIn nm2 (stepDatum (some (boundSourceState sub src)))]
                , outputs = [nextOut ownScript nm2 (stepDatum (some (Constr 2 [sub, I 2, I 40, B comm, B cv1, I cur1, I 32_768])))]
                , signatories = [prover]
                }
        -- totalLength == 32,768 (not > 32,768) rejected
        assertBudgetReject step2Script params2 txStartAtCap (Constr 1 [Constr 1 [I 0, I 0, I 2, I 32_768, B (BS.take 128 payload)]])
        -- Out-of-range fieldIdx = 9 rejected
        let txField9 = txStartAtCap {outputs = [nextOut ownScript nm2 (stepDatum (some (Constr 2 [sub, I 9, I 40, B comm, B cv1, I cur1, I 32_769])))]}
        assertBudgetReject step2Script params2 txField9 (Constr 1 [Constr 1 [I 0, I 0, I 9, I 32_769, B (BS.take 128 payload)]])
        -- Wrong final byte -> digest mismatch
        let outFinal = step03State sub 2 40 32_769
            txEnd = emptyTx {inputs = [threadIn nm2 (stepDatum (some stPre))], outputs = [nextOut terminalHash nm2 (stepDatum (some outFinal))], signatories = [prover]}
        assertBudgetReject step2Script params2 txEnd (Constr 1 [Constr 1 [I 0, I 0, B "\x34"]])
        -- Wrong argTag = 0 on Constr 2 state
        assertBudgetReject step2Script params2 txEnd (Constr 1 [Constr 0 [I 0, I 0, B "\x33"]])
        -- Non-128B non-final batch
        let stMid = Constr 2 [sub, I 2, I 40, B comm, B cv1, I cur1, I 32_769]
            txUnaligned = emptyTx {inputs = [threadIn nm2 (stepDatum (some stMid))], outputs = [nextOut ownScript nm2 (stepDatum (some stMid))], signatories = [prover]}
        assertBudgetReject step2Script params2 txUnaligned (Constr 1 [Constr 1 [I 0, I 0, B (BS.replicate 100 0x33)]])
        -- Intermediate hop sent to terminalHash instead of ownScript
        let txWrongMidScript =
              emptyTx
                { inputs = [threadIn nm2 (stepDatum (some (boundSourceState sub src)))]
                , outputs = [nextOut terminalHash nm2 (stepDatum (some stMid))]
                , signatories = [prover]
                }
        assertBudgetReject step2Script params2 txWrongMidScript (Constr 1 [Constr 1 [I 0, I 0, I 2, I 32_769, B (BS.take 128 payload)]])
    ]
  where
    step2Script = compiled fieldPreimageLengthMismatchStep02Accepted
    step3Script = compiled fieldPreimageLengthMismatchStep03
    params2 = step02Params threadCs
    params3 = step03Params threadCs
    nm2 = BS.pack cat4 <> hash28 0x37
    nm3 = BS.pack cat4 <> hash28 0x38

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "field_preimage_length_mismatch"
    [ differentialPort ledger "fraud_proofs/field_preimage_length_mismatch/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/field_preimage_length_mismatch/step_01.main.else" (purposeCases (step01Params threadCs))
    , differentialPort ledger "fraud_proofs/field_preimage_length_mismatch/step_02_accepted.main.spend" step02AcceptedCases
    , differentialPort ledger "fraud_proofs/field_preimage_length_mismatch/step_02_accepted.main.else" (purposeCases (step02Params threadCs))
    , differentialPort ledger "fraud_proofs/field_preimage_length_mismatch/step_02_forced.main.spend" step02ForcedCases
    , differentialPort ledger "fraud_proofs/field_preimage_length_mismatch/step_02_forced.main.else" (purposeCases (step02Params threadCs))
    , differentialPort ledger "fraud_proofs/field_preimage_length_mismatch/step_03.main.spend" step03Cases
    , differentialPort ledger "fraud_proofs/field_preimage_length_mismatch/step_03.main.else" (purposeCases (step03Params threadCs))
    , phase6OversizedTests
    ]
