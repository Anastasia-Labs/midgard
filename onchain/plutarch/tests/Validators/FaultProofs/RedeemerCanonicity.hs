{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @redeemer_canonicity@ (P053: @step_01@, @step_02@,
@step_02_data@, @step_03@) against the Aiken build.
-}
module Validators.FaultProofs.RedeemerCanonicity (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  be,
  blake,
  certIn,
  certifiedC,
  encItem,
  fpH,
  inlineC,
  rawC,
  rawIn,
  split,
 )
import Midgard.FaultProof.RedeemerCanonicity (
  dataChunkBytes,
  executionFailedRedeemerIndex,
  plutusExecutionFailedReasonTag,
  redeemerMalformedReasonTag,
 )
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Closing (..),
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  finalizeCases,
  inline,
  none,
  purposeCases,
  refAt,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture

-- Protocol identity & wire helpers --------------------------------------------

-- | Protocol category id for @redeemerCanonicity@ (@00000028@).
cat4 :: [Word8]
cat4 = [0, 0, 0, 0x28]

step02DataHash, step03Hash :: ByteString
step02DataHash = hash28 0x55
step03Hash = terminalHash

cborUint :: Integer -> ByteString
cborUint n
  | n < 0 = error "cborUint negative"
  | n < 24 = BS.singleton (fromInteger n)
  | n < 256 = BS.pack [0x18, fromInteger n]
  | n < 65_536 = "\x19" <> be 2 n
  | n < 4_294_967_296 = "\x1a" <> be 4 n
  | otherwise = "\x1b" <> be 8 n

-- | Canonical @MidgardRedeemerWitness@ item: @[purpose, pointer, bytes(data), [mem, steps]]@.
redeemerItemWith :: Integer -> Integer -> ByteString -> Integer -> Integer -> ByteString
redeemerItemWith purpose ptr dataBytes mem steps =
  "\x84" <> cborUint purpose <> cborUint ptr <> encItem dataBytes <> "\x82" <> cborUint mem <> cborUint steps

canonicalRedData :: ByteString
canonicalRedData = hex "9f0102ff"

malformedRedData :: ByteString
malformedRedData = hex "9f01ff00"

redeemerSpend, redeemerMint, redeemerObs, redeemerRecv :: ByteString
redeemerSpend = redeemerItemWith 0 0 canonicalRedData 100 200
redeemerMint = redeemerItemWith 1 256 (hex "00") 500_000 1_000_000
redeemerObs = redeemerItemWith 3 2 (hex "41ab") 10 20
redeemerRecv = redeemerItemWith 6 0 malformedRedData 1 2

-- | Oversized canonical redeemers (multi-chunk data span > 4,095B, chunked > 15,148B).
bigRedData :: ByteString
bigRedData = "\x9f" <> BS.replicate 4198 0x00 <> "\xff"

bigRedeemer :: ByteString
bigRedeemer = redeemerItemWith 0 0 bigRedData 10 20

hugeRedData :: ByteString
hugeRedData = "\x9f" <> BS.replicate 9000 0x00 <> "\xff"

hugeChunkedSpan :: ByteString
hugeChunkedSpan = "\x9f" <> BS.replicate 15_500 0x00 <> "\xff"

hugeChunkedRedeemer :: ByteString
hugeChunkedRedeemer = redeemerItemWith 0 0 hugeChunkedSpan 10 20

-- | Malformed field-8 envelopes.
envShort, envNonCanonOuter, envBadPurpose, envNonCanonPurpose, envNonCanonPtr :: ByteString
envEmptyData, envNonCanonExUnits, envTrailingByte, envBadDataMajor :: ByteString
envShort = hex "840000408201" -- 6 bytes < 7
envNonCanonOuter = hex "980400004100820102"
envBadPurpose = hex "8402004100820102" -- purpose 2 unsupported
envNonCanonPurpose = hex "841800004100820102"
envNonCanonPtr = hex "840018004100820102"
envEmptyData = hex "84000040820102" -- valid envelope, 0-byte data span
envNonCanonExUnits = hex "840000410098020102"
envTrailingByte = hex "840000410082010200"
envBadDataMajor = hex "84000000820102" -- data is uint 0 instead of bytes

malformedReason :: Integer -> Data
malformedReason idx = Constr redeemerMalformedReasonTag [I idx]

execFailedReason :: Integer -> Integer -> Data
execFailedReason kind idx = Constr plutusExecutionFailedReasonTag [I kind, I idx]

otherReason :: Data
otherReason = Constr 25 [I 0] -- OutputNonCanonical { 0 }

boundRedeemer :: Data -> ByteString -> Integer -> Data
boundRedeemer subj wsHash idx = Constr 0 [subj, B wsHash, I idx]

terminalState :: Data -> Bool -> Data
terminalState bound canon = Constr 0 [bound, boolD canon]

chunkHashesOf :: ByteString -> [ByteString]
chunkHashesOf raw = go 0
  where
    total = BS.length raw
    c = fromInteger dataChunkBytes
    go off
      | off >= total = []
      | otherwise = blake (BS.take c (BS.drop off raw)) : go (off + c)

dataScanState :: Data -> ByteString -> Integer -> ByteString -> Data
dataScanState bound spanBytes cursor root =
  Constr
    0
    [ bound
    , I (toInteger (BS.length spanBytes))
    , List (B <$> chunkHashesOf spanBytes)
    , I cursor
    , B root
    ]

stackRoot :: [Data] -> ByteString -> ByteString
stackRoot [] tailRoot = tailRoot
stackRoot (f : fs) tailRoot = blake (serialise f <> stackRoot fs tailRoot)

listFrame :: Bool -> Data
listFrame started = Constr 0 [boolD started]

mapFrame :: Integer -> Data
mapFrame remaining = Constr 1 [I remaining]

-- Fixtures --------------------------------------------------------------------

txBasic, txEmpty, txMalformed, txBig, txChunked :: TxFixture
txBasic = mkTxFixture baseBody {bRedeemers = [redeemerSpend, redeemerMint, redeemerObs, redeemerRecv]}
txEmpty = mkTxFixture baseBody {bRedeemers = []}
txMalformed =
  mkTxFixture
    baseBody
      { bRedeemers =
          [ envShort
          , envNonCanonOuter
          , envBadPurpose
          , envNonCanonPurpose
          , envNonCanonPtr
          , envEmptyData
          , envNonCanonExUnits
          , envTrailingByte
          , envBadDataMajor
          ]
      }
txBig = mkTxFixture baseBody {bRedeemers = [bigRedeemer]}
txChunked = mkTxFixture baseBody {bRedeemers = [hugeChunkedRedeemer]}

forcedKeyData :: Data
forcedKeyData = Constr 0 [B (bytes 32 0x74), I 17]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKeyData

accSub, forValidSub, forRej0Sub, forRejNegSub, forExecFailSub :: Data
accSub = acceptedSubject txBasic.tfTxId
forValidSub = forcedSubject txBasic.tfTxId forcedKeyBytes Nothing
forRej0Sub = forcedSubject txBasic.tfTxId forcedKeyBytes (Just (malformedReason 0))
forRejNegSub = forcedSubject txBasic.tfTxId forcedKeyBytes (Just (malformedReason (-1)))
forExecFailSub = forcedSubject txEmpty.tfTxId forcedKeyBytes (Just (execFailedReason 0 0))

-- | Tier-3 certified chunked reference inputs for field 8 of a 'TxFixture'.
fixtureChunkedRefs :: TxFixture -> ([TxInInfo], Data)
fixtureChunkedRefs tf =
  let preimage = tf.tfFields !! 8
      parts = split preimage
      chunkOut c = TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin (bytes 28 0x66)))) Nothing) (adaValue 2_000_000) (inline (B c)) Nothing
      chunks = [TxInInfo (refAt 0x45 n) (chunkOut c) | (n, c) <- zip [0 ..] parts]
      datum =
        Constr
          0
          [ B (bytes 28 0x66)
          , B tf.tfTxId
          , I 8
          , B (blake preimage)
          , I (toInteger (BS.length preimage))
          , List (B . blake <$> parts)
          ]
   in (certIn 1 datum : chunks, certifiedC 0 [1 .. toInteger (length chunks)])

-- Step 01 cases ---------------------------------------------------------------

step01Cases :: [Case]
step01Cases =
  let params = step1Params threadCs
      txPhasRoot = singleLeafRoot txBasic.tfTxId txBasic.tfNormalSource
      accHeader = headerDataFor txPhasRoot 1 emptyRoot 0 1_500 44 155_381
      accName = threadNameFor cat4 accHeader
      mkAccCase label expect idx outState chunked =
        let (tx, incl) =
              (if chunked then acceptedChunkedBlockTx else acceptedBlockTx)
                cat4
                accHeader
                txBasic
                txPhasRoot
                none
                outState
         in spend params label expect tx (Constr 1 [Constr 0 [acceptedSourceArg incl, I idx]])
      mkForCase label expect tf mReason idxD outState target =
        let leaf = forcedLeaf tf mReason
            (fPhasRoot, mem) = forcedMembership forcedKeyData leaf
            hdr = headerDataFor emptyRoot 0 fPhasRoot 1 1_500 44 155_381
            (tx0, src) = forcedContinueTx cat4 hdr mem none outState
            tx =
              if target == nextHash
                then tx0
                else tx0 {outputs = [nextOut target (threadNameFor cat4 hdr) (stepDatum (some outState))]}
         in spend params label expect tx (Constr 1 [Constr 0 [src, idxD]])
      accOut idx = boundRedeemer accSub txBasic.tfWitnessSetHash idx
      forOut tf mReason idx = boundRedeemer (forcedSubject tf.tfTxId forcedKeyBytes mReason) tf.tfWitnessSetHash idx
      (baseAccTx, baseAccIncl) = acceptedBlockTx cat4 accHeader txBasic txPhasRoot none (accOut 0)
      (baseForTx, baseForSrc) =
        let leaf = forcedLeaf txBasic (Just (malformedReason 0))
            (fPhasRoot, mem) = forcedMembership forcedKeyData leaf
            hdr = headerDataFor emptyRoot 0 fPhasRoot 1 1_500 44 155_381
         in forcedContinueTx cat4 hdr mem none (forOut txBasic (Just (malformedReason 0)) 0)
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          accName
          baseAccTx
          (acceptedContinueRed txBasic txPhasRoot (\src -> Constr 1 [Constr 0 [src, I 0]]))
      badNonIntOut = Constr 0 [accSub, B txBasic.tfWitnessSetHash, B "\x00"]
      (nonIntTx, nonIntIncl) = acceptedBlockTx cat4 accHeader txBasic txPhasRoot none badNonIntOut
   in [ mkAccCase "accepted source (raw) -> BoundRedeemerV1" Accept 0 (accOut 0) False
      , mkAccCase "accepted source (chunked) -> BoundRedeemerV1" Accept 0 (accOut 0) True
      , mkAccCase "accepted source with negative redeemer_index accepted at step 01" Accept (-1) (accOut (-1)) False
      , mkForCase "forced valid -> BoundRedeemerV1" Accept txBasic Nothing (I 0) (forOut txBasic Nothing 0) nextHash
      , mkForCase "forced RedeemerMalformed(0) -> BoundRedeemerV1" Accept txBasic (Just (malformedReason 0)) (I 0) (forOut txBasic (Just (malformedReason 0)) 0) nextHash
      , mkForCase "forced RedeemerMalformed(-1) -> BoundRedeemerV1" Accept txBasic (Just (malformedReason (-1))) (I (-1)) (forOut txBasic (Just (malformedReason (-1))) (-1)) nextHash
      , mkForCase "forced PlutusExecutionFailed(0, 0) with index -1 -> BoundRedeemerV1" Accept txEmpty (Just (execFailedReason 0 0)) (I executionFailedRedeemerIndex) (forOut txEmpty (Just (execFailedReason 0 0)) executionFailedRedeemerIndex) nextHash
      , mkForCase "forced PlutusExecutionFailed(3, 2) with index -1 -> BoundRedeemerV1" Accept txEmpty (Just (execFailedReason 3 2)) (I executionFailedRedeemerIndex) (forOut txEmpty (Just (execFailedReason 3 2)) executionFailedRedeemerIndex) nextHash
      , mkForCase "forced compound: PlutusExecutionFailed(0, 0) with index 0 -> BoundRedeemerV1" Accept txEmpty (Just (execFailedReason 0 0)) (I 0) (forOut txEmpty (Just (execFailedReason 0 0)) 0) nextHash
      , mkForCase "forced compound: ValueNotPreserved (Phase 12) with index 0 -> BoundRedeemerV1" Accept txBasic (Just (Constr 46 [])) (I 0) (forOut txBasic (Just (Constr 46 [])) 0) nextHash
      , mkForCase "forced compound: OutputNonCanonical binds index 0 (refused at step 03)" Accept txBasic (Just otherReason) (I 0) (forOut txBasic (Just otherReason) 0) nextHash
      , -- Rejections
        mkForCase "forced PlutusExecutionFailed with index -2 refused" Reject txEmpty (Just (execFailedReason 0 0)) (I (-2)) (forOut txEmpty (Just (execFailedReason 0 0)) (-2)) nextHash
      , mkForCase "forced RedeemerMalformed index mismatch refused" Reject txBasic (Just (malformedReason 0)) (I 1) (forOut txBasic (Just (malformedReason 0)) 1) nextHash
      , mkForCase "forced compound: ValueNotPreserved with negative index -1 refused" Reject txBasic (Just (Constr 46 [])) (I (-1)) (forOut txBasic (Just (Constr 46 [])) (-1)) nextHash
      , mkForCase "wrong next step hash refused" Reject txBasic (Just (malformedReason 0)) (I 0) (forOut txBasic (Just (malformedReason 0)) 0) step03Hash
      , mkForCase "tampered witness_set_hash in output datum refused" Reject txBasic (Just (malformedReason 0)) (I 0) (boundRedeemer forRej0Sub (bytes 32 0xee) 0) nextHash
      , spend params "non-integer redeemer_index in accepted source refused" Reject nonIntTx (Constr 1 [Constr 0 [acceptedSourceArg nonIntIncl, B "\x00"]])
      , -- ShapeOnly
        spend params "Args with third field" (ShapeOnly "source and redeemer_index are read and checked as before; the trailing field is unread") baseForTx (Constr 1 [Constr 0 [baseForSrc, I 0, I 9]])
      , spend params "Args under constructor 1" (ShapeOnly "Args is a one-constructor record with no arm to select") baseForTx (Constr 1 [Constr 1 [baseForSrc, I 0]])
      ]
        <> cancelCases step1Params accName none
        <> continueSkeleton
        <> [spend params "accepted source base sanity" Accept baseAccTx (Constr 1 [Constr 0 [acceptedSourceArg baseAccIncl, I 0]])]

-- Step 02 cases ---------------------------------------------------------------

step2Params :: CurrencySymbol -> [Data]
step2Params thread =
  [ B step02DataHash
  , B step03Hash
  , B (symbolBytes thread)
  , B fpH
  , B grammarPolicy
  ]

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x52
      params = step2Params threadCs
      mkRed inIdx outIdx openD absent gramOpt =
        Constr 1 [Constr 0 [I inIdx, I outIdx, openD, boolD absent, gramOpt]]
      mkTx refs inBound outTarget outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inBound))]
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , referenceInputs = refs
          , signatories = [prover]
          }
      run label expect refs inBound outTarget outSt openD absent gramOpt =
        let tx = mkTx refs inBound outTarget outSt
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress outTarget) tx) openD absent gramOpt)
      compactOf tf isForced = if isForced then tf.tfCompactForced else tf.tfCompactNormal
      openInline tf isForced = witnessOpening (compactOf tf isForced) tf.tfWitnessSetData (inlineC (tf.tfFields !! 8))
      rawOpenSingle tf isForced = ([rawIn 0 (B (tf.tfFields !! 8))], witnessOpening (compactOf tf isForced) tf.tfWitnessSetData (rawC 0))
      gramRefIn tf = TxInInfo grammarRef (grammarCertOut tf.tfTxId 8 tf.tfSpec.bRedeemers)
      gramWrongFieldIn tf = TxInInfo grammarRef (grammarCertOut tf.tfTxId 6 tf.tfSpec.bRedeemers)
      -- Bounds
      bSpend = boundRedeemer forRej0Sub txBasic.tfWitnessSetHash 0
      bMint = boundRedeemer (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (malformedReason 1))) txBasic.tfWitnessSetHash 1
      bObs = boundRedeemer (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (malformedReason 2))) txBasic.tfWitnessSetHash 2
      bRecv = boundRedeemer (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (malformedReason 3))) txBasic.tfWitnessSetHash 3
      bAcc0 = boundRedeemer accSub txBasic.tfWitnessSetHash 0
      bNeg = boundRedeemer forRejNegSub txBasic.tfWitnessSetHash (-1)
      bOob = boundRedeemer (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (malformedReason 4))) txBasic.tfWitnessSetHash 4
      bExecEmpty = boundRedeemer forExecFailSub txEmpty.tfWitnessSetHash (-1)
      bExecNonEmpty = boundRedeemer (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (execFailedReason 0 0))) txBasic.tfWitnessSetHash (-1)
      bBig = boundRedeemer (forcedSubject txBig.tfTxId forcedKeyBytes (Just (malformedReason 0))) txBig.tfWitnessSetHash 0
      bChunked = boundRedeemer (forcedSubject txChunked.tfTxId forcedKeyBytes (Just (malformedReason 0))) txChunked.tfWitnessSetHash 0
      bMalf i = boundRedeemer (forcedSubject txMalformed.tfTxId forcedKeyBytes (Just (malformedReason i))) txMalformed.tfWitnessSetHash i
      (rawRefsBasic, rawOpenBasic) = rawOpenSingle txBasic True
      (chunkRefs, chunkCarriage) = fixtureChunkedRefs txChunked
      chunkOpen = witnessOpening txChunked.tfCompactForced txChunked.tfWitnessSetData chunkCarriage
      baseSpendTx = mkTx [] bSpend step02DataHash (dataScanState bSpend canonicalRedData 0 "")
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseSpendTx
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress step02DataHash) tx)
             in mkRed i o (openInline txBasic True) False none
          )
   in [ run "spend redeemer (tier-1 inline, forced) -> step_02_data" Accept [] bSpend step02DataHash (dataScanState bSpend canonicalRedData 0 "") (openInline txBasic True) False none
      , run "spend redeemer (tier-1 inline, accepted) -> step_02_data" Accept [] bAcc0 step02DataHash (dataScanState bAcc0 canonicalRedData 0 "") (openInline txBasic False) False none
      , run "mint redeemer (purpose 1, multi-byte pointer/exunits) -> step_02_data" Accept [] bMint step02DataHash (dataScanState bMint (hex "00") 0 "") (openInline txBasic True) False none
      , run "observer redeemer (purpose 3) -> step_02_data" Accept [] bObs step02DataHash (dataScanState bObs (hex "41ab") 0 "") (openInline txBasic True) False none
      , run "receive redeemer (purpose 6, malformed data bytes still opens step_02_data)" Accept [] bRecv step02DataHash (dataScanState bRecv malformedRedData 0 "") (openInline txBasic True) False none
      , run "spend redeemer (tier-2 raw) -> step_02_data" Accept rawRefsBasic bSpend step02DataHash (dataScanState bSpend canonicalRedData 0 "") rawOpenBasic False none
      , run "spend redeemer (grammar-certified) -> step_02_data" Accept [gramRefIn txBasic] bSpend step02DataHash (dataScanState bSpend canonicalRedData 0 "") (openInline txBasic True) False (some (I 0))
      , run "multi-chunk data span (>4095B) -> DataScanStateV1 with 2 chunk hashes" Accept [] bBig step02DataHash (dataScanState bBig bigRedData 0 "") (openInline txBig True) False none
      , run "tier-3 certified chunked field 8 -> step_02_data" Accept chunkRefs bChunked step02DataHash (dataScanState bChunked hugeChunkedSpan 0 "") chunkOpen False none
      , -- Malformed envelopes -> TerminalStateV1(canonical = False) to step_03
        run "malformed envelope: < 7 bytes -> step_03 non-canonical" Accept [] (bMalf 0) step03Hash (terminalState (bMalf 0) False) (openInline txMalformed True) False none
      , run "malformed envelope: non-canonical outer array (98 04) -> step_03 non-canonical" Accept [] (bMalf 1) step03Hash (terminalState (bMalf 1) False) (openInline txMalformed True) False none
      , run "malformed envelope: unsupported purpose 2 -> step_03 non-canonical" Accept [] (bMalf 2) step03Hash (terminalState (bMalf 2) False) (openInline txMalformed True) False none
      , run "malformed envelope: non-canonical purpose (18 00) -> step_03 non-canonical" Accept [] (bMalf 3) step03Hash (terminalState (bMalf 3) False) (openInline txMalformed True) False none
      , run "malformed envelope: non-canonical pointer (18 00) -> step_03 non-canonical" Accept [] (bMalf 4) step03Hash (terminalState (bMalf 4) False) (openInline txMalformed True) False none
      , run "malformed envelope: empty data span (40) -> step_03 non-canonical" Accept [] (bMalf 5) step03Hash (terminalState (bMalf 5) False) (openInline txMalformed True) False none
      , run "malformed envelope: non-canonical ex_units array (98 02) -> step_03 non-canonical" Accept [] (bMalf 6) step03Hash (terminalState (bMalf 6) False) (openInline txMalformed True) False none
      , run "malformed envelope: trailing byte after steps -> step_03 non-canonical" Accept [] (bMalf 7) step03Hash (terminalState (bMalf 7) False) (openInline txMalformed True) False none
      , run "malformed envelope: wrong major for data -> step_03 non-canonical" Accept [] (bMalf 8) step03Hash (terminalState (bMalf 8) False) (openInline txMalformed True) False none
      , -- Coordinate-absent arm -> TerminalStateV1(canonical = True) to step_03
        run "absent arm: RedeemerMalformed(-1) walked -> step_03 canonical" Accept [] bNeg step03Hash (terminalState bNeg True) (openInline txBasic True) True none
      , run "absent arm: RedeemerMalformed(4 >= count) walked -> step_03 canonical" Accept [] bOob step03Hash (terminalState bOob True) (openInline txBasic True) True none
      , run "absent arm: RedeemerMalformed(4 >= count) grammar-certified -> step_03 canonical" Accept [gramRefIn txBasic] bOob step03Hash (terminalState bOob True) (openInline txBasic True) True (some (I 0))
      , run "absent arm: PlutusExecutionFailed on empty field 8 -> step_03 canonical" Accept [] bExecEmpty step03Hash (terminalState bExecEmpty True) (openInline txEmpty True) True none
      , -- Rejections
        run "absent arm: PlutusExecutionFailed on non-empty field 8 refused" Reject [] bExecNonEmpty step03Hash (terminalState bExecNonEmpty True) (openInline txBasic True) True none
      , run "absent arm: present index 0 claimed absent refused" Reject [] bSpend step03Hash (terminalState bSpend True) (openInline txBasic True) True none
      , run "absent arm: negative index with invalid opening refused (strict count eval)" Reject [] bNeg step03Hash (terminalState bNeg True) (openInline txEmpty True) True none
      , run "item arm: negative index -1 refused" Reject [] bNeg step03Hash (terminalState bNeg False) (openInline txBasic True) False none
      , run "item arm: out-of-range index 4 refused" Reject [] bOob step03Hash (terminalState bOob False) (openInline txBasic True) False none
      , run "wrong witness_set_hash anchor refused" Reject [] (boundRedeemer forRej0Sub (bytes 32 0xee) 0) step02DataHash (dataScanState (boundRedeemer forRej0Sub (bytes 32 0xee) 0) canonicalRedData 0 "") (openInline txBasic True) False none
      , run "wrong grammar cert field (6 instead of 8) refused" Reject [gramWrongFieldIn txBasic] bSpend step02DataHash (dataScanState bSpend canonicalRedData 0 "") (openInline txBasic True) False (some (I 0))
      , run "item routed to step_03 instead of step_02_data refused" Reject [] bSpend step03Hash (dataScanState bSpend canonicalRedData 0 "") (openInline txBasic True) False none
      , run "malformed item routed to step_02_data instead of step_03 refused" Reject [] (bMalf 0) step02DataHash (terminalState (bMalf 0) False) (openInline txMalformed True) False none
      , run "absent arm claiming canonical = False refused" Reject [] bOob step03Hash (terminalState bOob False) (openInline txBasic True) True none
      , -- ShapeOnly
        spend params "Args with sixth field" (ShapeOnly "all five step-02 fields are read and checked as before; the trailing field is unread") baseSpendTx (Constr 1 [Constr 0 [I 0, I 0, openInline txBasic True, boolD False, none, I 9]])
      , spend params "Args under constructor 1" (ShapeOnly "Args is a one-constructor record with no arm to select") baseSpendTx (Constr 1 [Constr 1 [I 0, I 0, openInline txBasic True, boolD False, none]])
      ]
        <> cancelCases step2Params name (some bSpend)
        <> continueSkeleton

-- Step 02 data cases ----------------------------------------------------------

step2DataParams :: CurrencySymbol -> [Data]
step2DataParams thread = [B step03Hash, B (symbolBytes thread)]

step02DataCases :: [Case]
step02DataCases =
  let name = BS.pack cat4 <> hash28 0x53
      params = step2DataParams threadCs
      mkRed inIdx outIdx win rev tailR budget =
        Constr 1 [Constr 0 [I inIdx, I outIdx, B win, List rev, B tailR, I budget]]
      mkTx inSt outTarget outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      run label expect inSt outTarget outSt win rev tailR budget =
        let tx = mkTx inSt outTarget outSt
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress outTarget) tx) win rev tailR budget)
      bRej = boundRedeemer forRej0Sub txBasic.tfWitnessSetHash 0
      bAcc = boundRedeemer accSub txBasic.tfWitnessSetHash 0
      openedCanon = dataScanState bRej canonicalRedData 0 ""
      listRoot0 = stackRoot [listFrame False] ""
      paused1Canon = dataScanState bRej canonicalRedData 1 listRoot0
      dNested = hex "9f9f00ffff"
      tailOuter = stackRoot [listFrame True] ""
      midNested = dataScanState bRej dNested 3 (stackRoot [listFrame True] tailOuter)
      afterCloseInner = dataScanState bRej dNested 4 tailOuter
      openedBadTrail = dataScanState bAcc malformedRedData 0 ""
      dNonMin = hex "1801"
      openedNonMin = dataScanState bAcc dNonMin 0 ""
      bigOpened = dataScanState bRej bigRedData 0 ""
      bigPaused1 = dataScanState bRej bigRedData 1 listRoot0
      corruptedBigChunk1 = BS.take 4095 bigRedData <> BS.cons 0xff (BS.drop 4096 bigRedData)
      hugeOpened = dataScanState bRej hugeRedData 0 ""
      hugeWin01 = BS.take 8190 hugeRedData
      hugePaused1 = dataScanState bRej hugeRedData 1 listRoot0
      exactEndSpan = "\xa1\x00\x9f" <> BS.replicate 8186 0x00 <> "\xff" -- 8190 bytes
      exactEndChunk1 = BS.drop 4095 exactEndSpan
      exactEndAtEnd = dataScanState bRej exactEndSpan 8190 (stackRoot [mapFrame 0] "")
      baseFinishTx = mkTx openedCanon step03Hash (terminalState bRej True)
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseFinishTx
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress step03Hash) tx)
             in mkRed i o canonicalRedData [] "" 10
          )
   in [ run "canonical data finished in one call -> step_03" Accept openedCanon step03Hash (terminalState bRej True) canonicalRedData [] "" 10
      , run "non-canonical trailing byte -> step_03 canonical=False" Accept openedBadTrail step03Hash (terminalState bAcc False) malformedRedData [] "" 10
      , run "non-canonical non-minimal int -> step_03 canonical=False" Accept openedNonMin step03Hash (terminalState bAcc False) dNonMin [] "" 10
      , run "paused read (budget 1) -> self-loop with stack_root" Accept openedCanon ownScript paused1Canon canonicalRedData [] "" 1
      , run "resumed read from stack_root -> step_03 canonical" Accept paused1Canon step03Hash (terminalState bRej True) canonicalRedData [listFrame False] "" 10
      , run "resumed read with non-empty tail_root pauses when revealed closes" Accept midNested ownScript afterCloseInner dNested [listFrame True] tailOuter 10
      , run "zero-budget pause stores identical state" Accept openedCanon ownScript openedCanon canonicalRedData [] "" 0
      , run "multi-chunk data (2 chunks, full=True): paused read" Accept bigOpened ownScript bigPaused1 bigRedData [] "" 1
      , run "multi-chunk data (3 chunks, full=False): 2-chunk window pause" Accept hugeOpened ownScript hugePaused1 hugeWin01 [] "" 1
      , run "exact chunk-boundary terminal (cursor == data_length == 8190) closes MapFrame(0)" Accept exactEndAtEnd step03Hash (terminalState bRej True) exactEndChunk1 [mapFrame 0] "" 10
      , -- Rejections
        run "forged revealed frames not hashing to stack_root refused" Reject paused1Canon step03Hash (terminalState bRej True) canonicalRedData [listFrame True] "" 10
      , run "hidden stack claimed empty refused" Reject paused1Canon step03Hash (terminalState bRej True) canonicalRedData [] "" 10
      , run "mismatched tail_root refused" Reject midNested ownScript afterCloseInner dNested [listFrame True] (bytes 32 0xee) 10
      , run "paused read routed to step_03 refused" Reject openedCanon step03Hash (terminalState bRej True) canonicalRedData [] "" 1
      , run "finished canonical read routed to ownScript refused" Reject openedCanon ownScript (terminalState bRej True) canonicalRedData [] "" 10
      , run "non-canonical data claimed canonical refused" Reject openedBadTrail step03Hash (terminalState bAcc True) malformedRedData [] "" 10
      , run "canonical data claimed non-canonical refused" Reject openedCanon step03Hash (terminalState bRej False) canonicalRedData [] "" 10
      , run "substituted window refused" Reject openedCanon step03Hash (terminalState bRej True) (hex "9f0103ff") [] "" 10
      , run "oversized window (+1 byte) refused" Reject openedCanon step03Hash (terminalState bRej True) (canonicalRedData <> "\x00") [] "" 10
      , run "multi-chunk missing 2nd chunk refused" Reject bigOpened ownScript bigPaused1 (BS.take 4095 bigRedData) [] "" 1
      , run "multi-chunk corrupted 2nd chunk refused" Reject bigOpened ownScript bigPaused1 corruptedBigChunk1 [] "" 1
      , -- ShapeOnly
        spend params "Args with seventh field" (ShapeOnly "all six step-02-data fields are read and checked as before; the trailing field is unread") baseFinishTx (Constr 1 [Constr 0 [I 0, I 0, B canonicalRedData, List [], B "", I 10, I 9]])
      , spend params "Args under constructor 1" (ShapeOnly "Args is a one-constructor record with no arm to select") baseFinishTx (Constr 1 [Constr 1 [I 0, I 0, B canonicalRedData, List [], B "", I 10]])
      ]
        <> cancelCases step2DataParams name (some openedCanon)
        <> continueSkeleton

-- Step 03 cases ---------------------------------------------------------------

step3Params :: Roles -> [Data]
step3Params r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy)]

step03Cases :: [Case]
step03Cases =
  let name = BS.pack cat4 <> hash28 0x54
      bAcc = boundRedeemer accSub txBasic.tfWitnessSetHash 0
      bForValid = boundRedeemer forValidSub txBasic.tfWitnessSetHash 0
      bForRej = boundRedeemer forRej0Sub txBasic.tfWitnessSetHash 0
      bForExec = boundRedeemer forExecFailSub txEmpty.tfWitnessSetHash (-1)
      badSubject = Constr 0 [I 2, I 0, I 0, B txBasic.tfTxId, B "", none]
      bBad = boundRedeemer badSubject txBasic.tfWitnessSetHash 0
      -- Compound-fault Direction B cases (Phase 8 RedeemerCanonicity convicts Phase 9..12)
      bForVnp0 = boundRedeemer (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 46 []))) txBasic.tfWitnessSetHash 0
      bForExec0 = boundRedeemer (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (execFailedReason 0 0))) txBasic.tfWitnessSetHash 0
      bForOutNC0 = boundRedeemer (forcedSubject txBasic.tfTxId forcedKeyBytes (Just otherReason)) txBasic.tfWitnessSetHash 0
      bForFee0 = boundRedeemer (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 6 []))) txBasic.tfWitnessSetHash 0
      closing =
        Closing
          { parameters = step3Params
          , threadName = name
          , established =
              [ ("accepted + non-canonical convicts", terminalState bAcc False)
              , ("forced valid + non-canonical convicts", terminalState bForValid False)
              , ("forced RedeemerMalformed + canonical convicts", terminalState bForRej True)
              , ("forced PlutusExecutionFailed + canonical (absent) convicts", terminalState bForExec True)
              , ("compound Direction B: Phase 12 ValueNotPreserved + non-canonical redeemer 0 convicts", terminalState bForVnp0 False)
              , ("compound Direction B: Phase 11 PlutusExecutionFailed + non-canonical redeemer 0 convicts", terminalState bForExec0 False)
              ]
          , refused =
              [ ("honest accepted + canonical refused", terminalState bAcc True)
              , ("honest forced valid + canonical refused", terminalState bForValid True)
              , ("honest forced RedeemerMalformed + non-canonical refused", terminalState bForRej False)
              , ("honest forced PlutusExecutionFailed + non-canonical refused", terminalState bForExec False)
              , ("compound Direction B: Phase 12 ValueNotPreserved + canonical redeemer 0 refused", terminalState bForVnp0 True)
              , ("compound Direction B: Phase 11 PlutusExecutionFailed + canonical redeemer 0 refused", terminalState bForExec0 True)
              , ("compound Direction B: Phase 8 OutputNonCanonical + non-canonical redeemer 0 refused", terminalState bForOutNC0 False)
              , ("compound Direction B: Phase 8 OutputNonCanonical + canonical redeemer 0 refused", terminalState bForOutNC0 True)
              , ("compound Direction B: Phase 2 FeeBelowMinimum + non-canonical redeemer 0 refused", terminalState bForFee0 False)
              , ("non-canonical subject refused", terminalState bBad False)
              ]
          }
   in finalizeCases closing
        <> cancelCases (\t -> step3Params roles {threadPolicy = t}) name (some (terminalState bAcc False))

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "redeemer_canonicity"
    [ differentialPort ledger "fraud_proofs/redeemer_canonicity/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/redeemer_canonicity/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/redeemer_canonicity/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/redeemer_canonicity/step_02.main.else" (purposeCases (step2Params threadCs))
    , differentialPort ledger "fraud_proofs/redeemer_canonicity/step_02_data.main.spend" step02DataCases
    , differentialPort ledger "fraud_proofs/redeemer_canonicity/step_02_data.main.else" (purposeCases (step2DataParams threadCs))
    , differentialPort ledger "fraud_proofs/redeemer_canonicity/step_03.main.spend" step03Cases
    , differentialPort ledger "fraud_proofs/redeemer_canonicity/step_03.main.else" (purposeCases (step3Params roles))
    ]
