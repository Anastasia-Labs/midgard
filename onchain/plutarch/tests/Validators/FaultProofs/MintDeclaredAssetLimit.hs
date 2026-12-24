{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @mint_declared_asset_limit@ (P042: @step_01@,
@step_02@, and @step_03@; byte-identical @step_04@ is verified in
@Validators.FaultProofs.ObserverOrderInvalid@) against the Aiken build.
-}
module Validators.FaultProofs.MintDeclaredAssetLimit (tests) where

import Control.Exception (evaluate)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  arrayHeader,
  be,
  blake,
  certIn,
  certifiedC,
  chunkIns,
  encItem,
  grammarCheckpoint,
  grammarDigest,
  split,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.FaultProof.MintDeclaredAssetLimit (
  mintDeclaredAssetLimitReasonTag,
  outcomeCrossing,
  outcomeNonCrossing,
  outcomeScanning,
 )
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated, preprodScripts, units)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  bytes,
  cancelCases,
  continueCases,
  none,
  purposeCases,
  refAt,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 0x2c]

step03Hash, step04Hash :: ByteString
step03Hash = scanHash
step04Hash = terminalHash

mintLimitReason :: Integer -> Data
mintLimitReason idx = Constr mintDeclaredAssetLimitReasonTag [I idx]

wrongReason :: Data
wrongReason = Constr 16 [I 0] -- ObserverOrderInvalid

-- CBOR mint-item builders -----------------------------------------------------

cborHead :: Word8 -> Integer -> ByteString
cborHead major n
  | n < 24 = BS.singleton (major * 32 + fromInteger n)
  | n < 256 = BS.pack [major * 32 + 24, fromInteger n]
  | n < 65_536 = BS.singleton (major * 32 + 25) <> be 2 n
  | otherwise = BS.singleton (major * 32 + 26) <> be 4 n

cborInt :: Integer -> ByteString
cborInt n
  | n >= 0 = cborHead 0 n
  | otherwise = cborHead 1 (-1 - n)

cborBytes :: ByteString -> ByteString
cborBytes bs = cborHead 2 (toInteger (BS.length bs)) <> bs

mintItem :: ByteString -> [(ByteString, Integer)] -> ByteString
mintItem pol entries =
  "\x82\x58\x1c"
    <> pol
    <> cborHead 5 (toInteger (length entries))
    <> mconcat [cborBytes nm <> cborInt qty | (nm, qty) <- entries]

-- | Policy declaring @declaredCount@ assets with a tiny body (for crossing tests:
-- @policy_header_v1@ decides crossing before scanning the body).
mintItemDeclared :: ByteString -> Integer -> ByteString
mintItemDeclared pol declaredCount =
  "\x82\x58\x1c" <> pol <> cborHead 5 declaredCount <> "\x41\x01\x01"

polA, polB :: ByteString
polA = hash28 0x11
polB = hash28 0x22

itemA1, itemA3, itemBCross, itemBTwo :: ByteString
itemA1 = mintItem polA [("\x01", 1)]
itemA3 = mintItem polA [("\x01", 1), ("\x02", -5), ("\x03", 10)]
itemBTwo = mintItem polB [("\x01", 2), ("\x02", -3)]
itemBCross = mintItemDeclared polB 16_384

-- Fixtures --------------------------------------------------------------------

txTwo, txCross, txEmpty, txTier3, txTier3_16382, txMalfTarget, txEarlyCross, txUnsorted, txMalfEarlier, txZeroQtyEarlier :: TxFixture
txTwo = mkTxFixture baseBody {bMint = [itemA3, itemBTwo]}
txCross = mkTxFixture baseBody {bMint = [itemA1, itemBCross]}
txEmpty = mkTxFixture baseBody {bMint = []}
txTier3 = mkTxFixture baseBody {bMint = [mintItem (polAt i) [("", 1)] | i <- [0 .. 907]]}
txTier3_16382 = mkTxFixture baseBody {bMint = replicate 16_381 "" <> [itemBCross]}
txMalfTarget = mkTxFixture baseBody {bMint = ["\x00"]}
txEarlyCross = mkTxFixture baseBody {bMint = [mintItemDeclared polA 16_385, itemBTwo]}
txUnsorted = mkTxFixture baseBody {bMint = [itemBTwo, itemA1]}
txMalfEarlier = mkTxFixture baseBody {bMint = ["\x00", itemBTwo]}
txZeroQtyEarlier = mkTxFixture baseBody {bMint = [mintItem polA [("\x01", 0)], itemBTwo]}

polAt :: Int -> ByteString
polAt i = BS.replicate 26 0x10 <> be 2 (toInteger i)

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7e

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x74), I 42]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

-- State constructors ----------------------------------------------------------

boundPolicyD :: Data -> Integer -> Data
boundPolicyD subj idx = Constr 0 [subj, I idx]

authBoundD :: Data -> Integer -> Data
authBoundD subj idx = Constr 0 [boundPolicyD subj idx]

authGrammarD :: Data -> Integer -> ByteString -> Maybe (Integer, Integer) -> Data
authGrammarD subj idx ckHash mExt =
  Constr 1 [boundPolicyD subj idx, B ckHash, maybe none (\(o, l) -> some (Constr 0 [I o, I l])) mExt]

itemPayloadExtent :: [ByteString] -> Int -> (Integer, Integer)
itemPayloadExtent items idx =
  let hdrLen = toInteger (BS.length (arrayHeader (length items)))
      offBefore = hdrLen + sum (toInteger . BS.length . encItem <$> take idx items)
      item = items !! idx
      itemLen = toInteger (BS.length item)
      wrapLen = toInteger (BS.length (encItem item)) - itemLen
   in (offBefore + wrapLen, itemLen)

foldStateD ::
  Data ->
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Data
foldStateD subj polIdx tPol tDecl ckHash acc prevPol activePol itemCur assetsRem polAssetCur prevAsset outcome =
  Constr
    0
    [ subj
    , I polIdx
    , B tPol
    , I tDecl
    , B ckHash
    , I acc
    , B prevPol
    , B activePol
    , I itemCur
    , I assetsRem
    , I polAssetCur
    , B prevAsset
    , I outcome
    ]

decisionD :: Data -> Integer -> Bool -> Data
decisionD subj idx crossing = Constr 0 [subj, I idx, boolD crossing]

-- Step 1 ----------------------------------------------------------------------

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      accSt idx = authBoundD (acceptedSubject txCross.tfTxId) idx
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc txCross txPhasRoot none (accSt 1)
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txCross txPhasRoot none (accSt 1)
      (txNegAcc, inclNegAcc) = acceptedBlockTx cat4 hdrAcc txCross txPhasRoot none (accSt (-1))
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txCross Nothing)
      (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txTwo (Just (mintLimitReason 1)))
      (fRootNeg, fMemNeg) = forcedMembership forcedKey (forcedLeaf txTwo (Just (mintLimitReason (-1))))
      (fRootWR, fMemWR) = forcedMembership forcedKey (forcedLeaf txTwo (Just wrongReason))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFR = headerDataFor emptyRoot 0 fRootR 1 10 44 155_381
      hdrFNeg = headerDataFor emptyRoot 0 fRootNeg 1 10 44 155_381
      hdrFWR = headerDataFor emptyRoot 0 fRootWR 1 10 44 155_381
      (txFV, srcFV) = forcedContinueTx cat4 hdrFV fMemV none (authBoundD (forcedSubject txCross.tfTxId forcedKeyBytes Nothing) 1)
      (txFR, srcFR) = forcedContinueTx cat4 hdrFR fMemR none (authBoundD (forcedSubject txTwo.tfTxId forcedKeyBytes (Just (mintLimitReason 1))) 1)
      (txFNeg, srcFNeg) = forcedContinueTx cat4 hdrFNeg fMemNeg none (authBoundD (forcedSubject txTwo.tfTxId forcedKeyBytes (Just (mintLimitReason (-1)))) (-1))
      (txFWR, srcFWR) = forcedContinueTx cat4 hdrFWR fMemWR none (authBoundD (forcedSubject txTwo.tfTxId forcedKeyBytes (Just wrongReason)) 1)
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
          (acceptedContinueRed txCross txPhasRoot (\s -> mkRed s 1))
   in [ spend params "AcceptedSource: direct phas policy_index 1" Accept txDirect (mkRed (acceptedSourceArg inclDirect) 1)
      , spend params "AcceptedSource: published-chunk policy_index 1" Accept txChunk (mkRed (acceptedSourceArg inclChunk) 1)
      , spend params "AcceptedSource: negative policy_index -1 refused" Reject txNegAcc (mkRed (acceptedSourceArg inclNegAcc) (-1))
      , spend params "ForcedSource: valid leaf policy_index 1" Accept txFV (mkRed srcFV 1)
      , spend params "ForcedSource: rejected leaf matching MintDeclaredAssetLimit 1" Accept txFR (mkRed srcFR 1)
      , spend params "ForcedSource: rejected leaf negative policy_index -1 binds" Accept txFNeg (mkRed srcFNeg (-1))
      , spend params "ForcedSource: wrong rejection reason refused" Reject txFWR (mkRed srcFWR 1)
      , spend params "ForcedSource: mismatched policy_index vs reason refused" Reject txFR (mkRed srcFR 0)
      , spend params "ShapeOnly: Args extra trailing field" (ShapeOnly "only source and policy_index are read; trailing field reaches no output") txDirect (Constr 1 [Constr 0 [acceptedSourceArg inclDirect, I 1, I 9]])
      ]
        <> cancelCases step1Params name none
        <> continueSkeleton

-- Step 2 ----------------------------------------------------------------------

step2Params :: CurrencySymbol -> [Data]
step2Params thread = [B step03Hash, B step04Hash, B (symbolBytes thread), B fpPolicy]

step02Tier3Case :: Case
step02Tier3Case =
  let name = BS.pack cat4 <> hash28 0x42
      params = step2Params threadCs
      f5Tier3 = txTier3.tfFields !! 5
      totTier3 = toInteger (BS.length f5Tier3)
      tier3Cert = Constr 0 [B (hash28 0x66), B txTier3.tfTxId, I 5, B (blake f5Tier3), I totTier3, List (B . blake <$> split f5Tier3)]
      -- Use distinct reference OutRefs (0xd0/0xd1) so chunk 1 does not collide with StepCases.ownRef (0x44#1).
      tier3Refs =
        (certIn 1 tier3Cert) {txInInfoOutRef = refAt 0xd0 0}
          : [r {txInInfoOutRef = refAt 0xd1 i} | (i, r) <- zip [0 ..] (chunkIns f5Tier3)]
      openTier3 = bodyOpening txTier3.tfCompactNormal (certifiedC 0 [1, 2, 3])
      accTier3 = acceptedSubject txTier3.tfTxId
      gcTier3 = grammarCheckpoint txTier3.tfTxId 5 (blake f5Tier3) totTier3 908 908 totTier3
      gcTier3Hash = grammarDigest gcTier3
      ext900 = itemPayloadExtent txTier3.tfSpec.bMint 900
      wcTier3_0 = walkCheckpoint txTier3.tfTxId 5 totTier3 908 0 3
      initTier3_900 = foldStateD accTier3 900 (polAt 900) 1 (walkDigest wcTier3_0) 0 "" "" 0 0 0 "" outcomeScanning
      txFinishTier3 =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (authGrammarD accTier3 900 gcTier3Hash (Just ext900))))]
          , referenceInputs = tier3Refs
          , outputs = [nextOut step03Hash name (stepDatum (some initTier3_900))]
          , signatories = [prover]
          }
   in spend
        params
        "FinishGrammar: Tier-3 32 KB mint (908 policies, index 900) stays within budget"
        Accept
        txFinishTier3
        (Constr 1 [Constr 3 [I 0, I 0, openTier3, B gcTier3]])

step02Tier3_16382Case :: Case
step02Tier3_16382Case =
  let name = BS.pack cat4 <> hash28 0x44
      params = step2Params threadCs
      f5 = txTier3_16382.tfFields !! 5
      tot = toInteger (BS.length f5)
      parts = split f5
      cert = Constr 0 [B (hash28 0x67), B txTier3_16382.tfTxId, I 5, B (blake f5), I tot, List (B . blake <$> parts)]
      refs =
        (certIn 1 cert) {txInInfoOutRef = refAt 0xd2 0}
          : [r {txInInfoOutRef = refAt 0xd3 i} | (i, r) <- zip [0 ..] (chunkIns f5)]
      open16382 = bodyOpening txTier3_16382.tfCompactNormal (certifiedC 0 [1 .. toInteger (length parts)])
      acc16382 = acceptedSubject txTier3_16382.tfTxId
      gc = grammarCheckpoint txTier3_16382.tfTxId 5 (blake f5) tot 16_382 16_382 tot
      gcHash = grammarDigest gc
      ext16381 = itemPayloadExtent txTier3_16382.tfSpec.bMint 16_381
      wc0 = walkCheckpoint txTier3_16382.tfTxId 5 tot 16_382 0 3
      init16381 = foldStateD acc16382 16_381 polB 16_384 (walkDigest wc0) 0 "" "" 0 0 0 "" outcomeScanning
      txFinish =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (authGrammarD acc16382 16_381 gcHash (Just ext16381))))]
          , referenceInputs = refs
          , outputs = [nextOut step03Hash name (stepDatum (some init16381))]
          , signatories = [prover]
          }
   in spend
        params
        "FinishGrammar: Tier-3 16,382-item mint (index 16,381) O(1) stays within budget"
        Accept
        txFinish
        (Constr 1 [Constr 3 [I 0, I 0, open16382, B gc]])

assertTier3Budget :: String -> Case -> Integer -> Integer -> TestTree
assertTier3Budget label c maxCpu maxMem = testCase label $ do
  let title = "fraud_proofs/mint_declared_asset_limit/step_02.main.spend"
      script = case Map.lookup title preprodScripts of
        Just s -> s
        Nothing -> error ("no ported script is titled " <> Text.unpack title)
  _ <- evaluate (length (show (c.params, toData c.scriptContext)))
  let (res, ExBudget cpu mem) = evaluated script (c.params <> [toData c.scriptContext])
      cpuN = units cpu
      memN = units mem
  case res of
    Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())) -> do
      assertBool ("CPU exceeds cap " <> show maxCpu <> ": " <> show cpuN) (cpuN < maxCpu)
      assertBool ("MEM exceeds cap " <> show maxMem <> ": " <> show memN) (memN < maxMem)
    _ -> assertFailure "expected Plutarch script to accept"

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x42
      params = step2Params threadCs
      f5Two = txTwo.tfFields !! 5
      f5Cross = txCross.tfFields !! 5
      f5Empty = txEmpty.tfFields !! 5
      openTwo = bodyOpening txTwo.tfCompactNormal (Constr 0 [B f5Two])
      openTwoForced = bodyOpening txTwo.tfCompactForced (Constr 0 [B f5Two])
      openCross = bodyOpening txCross.tfCompactNormal (Constr 0 [B f5Cross])
      openEmpty = bodyOpening txEmpty.tfCompactNormal (Constr 0 [B f5Empty])
      totTwo = toInteger (BS.length f5Two)
      totCross = toInteger (BS.length f5Cross)
      hdr1 = toInteger (BS.length (arrayHeader 2))
      offAfter1 = hdr1 + toInteger (BS.length (encItem itemA3))
      -- Grammar checkpoints for txTwo (2 items)
      gc1 = grammarCheckpoint txTwo.tfTxId 5 (blake f5Two) totTwo 2 1 offAfter1
      gc1Hash = grammarDigest gc1
      gc2 = grammarCheckpoint txTwo.tfTxId 5 (blake f5Two) totTwo 2 2 totTwo
      gc2Hash = grammarDigest gc2
      extTwo1 = itemPayloadExtent txTwo.tfSpec.bMint 1
      -- Direction B malformed target item at policy_index 0 -> step_04 False
      f5Malf = txMalfTarget.tfFields !! 5
      openMalfForced = bodyOpening txMalfTarget.tfCompactForced (Constr 0 [B f5Malf])
      openMalfNorm = bodyOpening txMalfTarget.tfCompactNormal (Constr 0 [B f5Malf])
      frcMalf = forcedSubject txMalfTarget.tfTxId forcedKeyBytes (Just (mintLimitReason 0))
      accMalf = acceptedSubject txMalfTarget.tfTxId
      -- Walk checkpoints at start
      wcTwo0 = walkCheckpoint txTwo.tfTxId 5 totTwo 2 0 hdr1
      wcTwo0Hash = walkDigest wcTwo0
      wcCross0 = walkCheckpoint txCross.tfTxId 5 totCross 2 0 hdr1
      wcCross0Hash = walkDigest wcCross0
      accTwo = acceptedSubject txTwo.tfTxId
      accCross = acceptedSubject txCross.tfTxId
      accEmpty = acceptedSubject txEmpty.tfTxId
      frcTwoNeg = forcedSubject txTwo.tfTxId forcedKeyBytes (Just (mintLimitReason (-1)))
      frcTwoAbs = forcedSubject txTwo.tfTxId forcedKeyBytes (Just (mintLimitReason 2))
      mkTx inSt target outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut target name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      initTwo1 = foldStateD accTwo 1 polB 2 wcTwo0Hash 0 "" "" 0 0 0 "" outcomeScanning
      initCross1 = foldStateD accCross 1 polB 16_384 wcCross0Hash 0 "" "" 0 0 0 "" outcomeScanning
      baseDirectTx = mkTx (authBoundD accCross 1) step03Hash initCross1
      redDirect op i o = Constr 1 [Constr 0 [I i, I o, op]]
      redStart op bud i o = Constr 1 [Constr 1 [I i, I o, op, I bud]]
      redResume op ck bud i o = Constr 1 [Constr 2 [I i, I o, op, B ck, I bud]]
      redFinish op ck i o = Constr 1 [Constr 3 [I i, I o, op, B ck]]
      redAbsent op ck i o = Constr 1 [Constr 4 [I i, I o, op, B ck]]
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseDirectTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress step03Hash) tx) in redDirect openCross i o)
   in [ spend params "AuthenticateDirect: valid target policy -> step_03" Accept baseDirectTx (redDirect openCross 0 0)
      , spend params "AuthenticateDirect: out-of-range policy_index refused" Reject (mkTx (authBoundD accTwo 2) step03Hash initTwo1) (redDirect openTwo 0 0)
      , spend params "AuthenticateDirect: from Grammar state refused" Reject (mkTx (authGrammarD accTwo 1 gc2Hash (Just extTwo1)) step03Hash initTwo1) (redDirect openTwo 0 0)
      , spend params "AuthenticateDirect: Direction B malformed target policy -> step_04 False" Accept (mkTx (authBoundD frcMalf 0) step04Hash (decisionD frcMalf 0 False)) (redDirect openMalfForced 0 0)
      , spend params "AuthenticateDirect: Direction A malformed target policy refused" Reject (mkTx (authBoundD accMalf 0) step04Hash (decisionD accMalf 0 False)) (redDirect openMalfNorm 0 0)
      , spend params "StartGrammar: budget 1 certifies item 0 -> self-loop" Accept (mkTx (authBoundD accTwo 1) ownScript (authGrammarD accTwo 1 gc1Hash Nothing)) (redStart openTwo 1 0 0)
      , spend params "StartGrammar: budget 24 certifies all 2 items -> self-loop" Accept (mkTx (authBoundD accTwo 1) ownScript (authGrammarD accTwo 1 gc2Hash (Just extTwo1))) (redStart openTwo 24 0 0)
      , spend params "StartGrammar: budget 0 refused" Reject (mkTx (authBoundD accTwo 1) ownScript (authGrammarD accTwo 1 gc1Hash Nothing)) (redStart openTwo 0 0 0)
      , spend params "StartGrammar: budget 25 (> 24) refused" Reject (mkTx (authBoundD accTwo 1) ownScript (authGrammarD accTwo 1 gc2Hash (Just extTwo1))) (redStart openTwo 25 0 0)
      , spend params "ResumeGrammar: item 1 -> complete grammar -> self-loop" Accept (mkTx (authGrammarD accTwo 1 gc1Hash Nothing) ownScript (authGrammarD accTwo 1 gc2Hash (Just extTwo1))) (redResume openTwo gc1 1 0 0)
      , spend params "ResumeGrammar: already complete grammar refused" Reject (mkTx (authGrammarD accTwo 1 gc2Hash (Just extTwo1)) ownScript (authGrammarD accTwo 1 gc2Hash (Just extTwo1))) (redResume openTwo gc2 1 0 0)
      , spend params "FinishGrammar: complete grammar -> step_03 FoldStateV1" Accept (mkTx (authGrammarD accTwo 1 gc2Hash (Just extTwo1)) step03Hash initTwo1) (redFinish openTwo gc2 0 0)
      , step02Tier3Case
      , step02Tier3_16382Case
      , spend params "FinishGrammar: incomplete grammar refused" Reject (mkTx (authGrammarD accTwo 1 gc1Hash Nothing) step03Hash initTwo1) (redFinish openTwo gc1 0 0)
      , spend params "AuthenticateAbsent: negative policy_index short-circuits without opening -> step_04" Accept (mkTx (authBoundD frcTwoNeg (-1)) step04Hash (decisionD frcTwoNeg (-1) False)) (redAbsent (Constr 0 [B "", Constr 0 [B ""]]) "ignored" 0 0)
      , spend params "AuthenticateAbsent: Bound state count <= policy_index -> step_04" Accept (mkTx (authBoundD frcTwoAbs 2) step04Hash (decisionD frcTwoAbs 2 False)) (redAbsent openTwoForced "" 0 0)
      , spend params "AuthenticateAbsent: Bound state non-empty checkpoint_bytes refused" Reject (mkTx (authBoundD frcTwoAbs 2) step04Hash (decisionD frcTwoAbs 2 False)) (redAbsent openTwoForced "x" 0 0)
      , spend params "AuthenticateAbsent: Bound state in-range index 1 refused" Reject (mkTx (authBoundD accTwo 1) step04Hash (decisionD accTwo 1 False)) (redAbsent openTwo "" 0 0)
      , spend params "AuthenticateAbsent: empty mint field index 0 -> step_04" Accept (mkTx (authBoundD accEmpty 0) step04Hash (decisionD accEmpty 0 False)) (redAbsent openEmpty "" 0 0)
      , spend params "AuthenticateAbsent: Grammar state count <= policy_index -> step_04" Accept (mkTx (authGrammarD frcTwoAbs 2 gc2Hash Nothing) step04Hash (decisionD frcTwoAbs 2 False)) (redAbsent openTwoForced gc2 0 0)
      , spend params "AuthenticateAbsent: Grammar state in-range index 1 refused" Reject (mkTx (authGrammarD accTwo 1 gc2Hash (Just extTwo1)) step04Hash (decisionD accTwo 1 False)) (redAbsent openTwo gc2 0 0)
      , spend params "ShapeOnly: AuthenticateDirect trailing field" (ShapeOnly "AuthenticateDirect reads only input_index, output_index and opening") baseDirectTx (Constr 1 [Constr 0 [I 0, I 0, openCross, I 7]])
      ]
        <> cancelCases step2Params name (some (authBoundD accCross 1))
        <> continueSkeleton

-- Step 3 ----------------------------------------------------------------------

step3Params :: CurrencySymbol -> [Data]
step3Params thread = [B step04Hash, B (symbolBytes thread), B fpPolicy]

step03Cases :: [Case]
step03Cases =
  let name = BS.pack cat4 <> hash28 0x43
      params = step3Params threadCs
      f5Two = txTwo.tfFields !! 5
      f5Cross = txCross.tfFields !! 5
      openTwo = bodyOpening txTwo.tfCompactNormal (Constr 0 [B f5Two])
      openCross = bodyOpening txCross.tfCompactNormal (Constr 0 [B f5Cross])
      totTwo = toInteger (BS.length f5Two)
      totCross = toInteger (BS.length f5Cross)
      hdr = 1
      offTwo1 = hdr + toInteger (BS.length (encItem itemA3))
      wcTwo0 = walkCheckpoint txTwo.tfTxId 5 totTwo 2 0 hdr
      wcTwo1 = walkCheckpoint txTwo.tfTxId 5 totTwo 2 1 offTwo1
      wcCross0 = walkCheckpoint txCross.tfTxId 5 totCross 2 0 hdr
      accTwo = acceptedSubject txTwo.tfTxId
      accCross = acceptedSubject txCross.tfTxId
      -- Exact offsets inside itemA3: \x82\x58\x1c (3) + polA (28) + \xa3 (1) = 32; entry 0: \x41\x01\x01 (3) -> 35; entry 1: \x41\x02\x24 (3) -> 38
      initTwo = foldStateD accTwo 1 polB 2 (walkDigest wcTwo0) 0 "" "" 0 0 0 "" outcomeScanning
      -- Budget 8: opens itemA3 (cost 8, 0 left -> pauses open at offset 32, assetsRem=3)
      afterOpenA3 = foldStateD accTwo 1 polB 2 (walkDigest wcTwo0) 0 "" polA 32 3 0 "" outcomeScanning
      -- Budget 10 from initTwo: opens itemA3 (8) + consumes 2 of 3 assets (2) -> cursor 38, rem 1, polAssetCur 2, prev "\x02", acc 2
      afterA3Part = foldStateD accTwo 1 polB 2 (walkDigest wcTwo0) 2 "" polA 38 1 2 "\x02" outcomeScanning
      -- Budget 1 from afterA3Part: closes itemA3 -> advances checkpoint to wcTwo1, activePol "", prevPol polA, acc 3
      afterA3Done = foldStateD accTwo 1 polB 2 (walkDigest wcTwo1) 3 polA "" 0 0 0 "" outcomeScanning
      -- Full crossing fixture
      initCross = foldStateD accCross 1 polB 16_384 (walkDigest wcCross0) 0 "" "" 0 0 0 "" outcomeScanning
      -- Direction B resilience fixtures (earlier crossing, unsorted policies, malformed policy, malformed asset)
      mkDirBCase label expect tf isDirB targetPol targetDecl =
        let f5 = tf.tfFields !! 5
            tot = toInteger (BS.length f5)
            wc0 = walkCheckpoint tf.tfTxId 5 tot 2 0 1
            subj =
              if isDirB
                then forcedSubject tf.tfTxId forcedKeyBytes (Just (mintLimitReason 1))
                else acceptedSubject tf.tfTxId
            op = bodyOpening (if isDirB then tf.tfCompactForced else tf.tfCompactNormal) (Constr 0 [B f5])
            initSt = foldStateD subj 1 targetPol targetDecl (walkDigest wc0) 0 "" "" 0 0 0 "" outcomeScanning
         in spend params label expect (mkTx initSt step04Hash (decisionD subj 1 False)) (mkRed op wc0 30 0 0)
      mkTx inSt target outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut target name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      mkRed op ck bud i o = Constr 1 [Constr 0 [I i, I o, op, B ck, I bud]]
      baseTx = mkTx initCross step04Hash (decisionD accCross 1 True)
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress step04Hash) tx) in mkRed openCross wcCross0 20 i o)
   in [ spend params "crossing: 1 + 16384 > 16384 decides crossing True -> step_04" Accept baseTx (mkRed openCross wcCross0 20 0 0)
      , spend params "non-crossing: 3 + 2 <= 16384 in one tx -> step_04 False" Accept (mkTx initTwo step04Hash (decisionD accTwo 1 False)) (mkRed openTwo wcTwo0 30 0 0)
      , spend params "staged: budget 8 opens policy 0 with 0 asset budget -> self-loop" Accept (mkTx initTwo ownScript afterOpenA3) (mkRed openTwo wcTwo0 8 0 0)
      , spend params "staged: budget 10 opens policy 0 and consumes 2 of 3 assets -> self-loop" Accept (mkTx initTwo ownScript afterA3Part) (mkRed openTwo wcTwo0 10 0 0)
      , spend params "staged: budget 1 resumes open policy 0 and closes it -> advances checkpoint" Accept (mkTx afterA3Part ownScript afterA3Done) (mkRed openTwo wcTwo0 1 0 0)
      , spend params "staged: resumed at policy 1 finishes non-crossing -> step_04 False" Accept (mkTx afterA3Done step04Hash (decisionD accTwo 1 False)) (mkRed openTwo wcTwo1 10 0 0)
      , mkDirBCase "Direction B: earlier crossing at policy 0 -> step_04 False" Accept txEarlyCross True polB 2
      , mkDirBCase "Direction A: earlier crossing at policy 0 refused" Reject txEarlyCross False polB 2
      , mkDirBCase "Direction B: unsorted policies (polB before polA) -> step_04 False" Accept txUnsorted True polA 1
      , mkDirBCase "Direction A: unsorted policies refused" Reject txUnsorted False polA 1
      , mkDirBCase "Direction B: malformed earlier policy 0 -> step_04 False" Accept txMalfEarlier True polB 2
      , mkDirBCase "Direction A: malformed earlier policy 0 refused" Reject txMalfEarlier False polB 2
      , mkDirBCase "Direction B: malformed earlier asset (zero qty) -> step_04 False" Accept txZeroQtyEarlier True polB 2
      , mkDirBCase "Direction A: malformed earlier asset (zero qty) refused" Reject txZeroQtyEarlier False polB 2
      , spend params "budget 7 (< fold_policy_cost 8) makes no progress -> refused" Reject (mkTx initTwo ownScript initTwo) (mkRed openTwo wcTwo0 7 0 0)
      , spend params "budget 0 refused" Reject (mkTx initTwo ownScript initTwo) (mkRed openTwo wcTwo0 0 0 0)
      , spend params "budget 193 (> 192) refused" Reject (mkTx initCross step04Hash (decisionD accCross 1 True)) (mkRed openCross wcCross0 193 0 0)
      , spend params "already decided outcome 1 refused" Reject (mkTx (foldStateD accCross 1 polB 16_384 (walkDigest wcCross0) 0 "" "" 0 0 0 "" outcomeCrossing) step04Hash (decisionD accCross 1 True)) (mkRed openCross wcCross0 20 0 0)
      , spend params "already decided outcome 2 refused" Reject (mkTx (foldStateD accTwo 1 polB 2 (walkDigest wcTwo0) 0 "" "" 0 0 0 "" outcomeNonCrossing) step04Hash (decisionD accTwo 1 False)) (mkRed openTwo wcTwo0 20 0 0)
      , spend params "wrong checkpoint bytes refused" Reject (mkTx initTwo step04Hash (decisionD accTwo 1 False)) (mkRed openTwo wcTwo1 30 0 0)
      , spend params "ShapeOnly: Args trailing field" (ShapeOnly "only input_index, output_index, opening, checkpoint_bytes and budget are read") baseTx (Constr 1 [Constr 0 [I 0, I 0, openCross, B wcCross0, I 20, I 9]])
      ]
        <> cancelCases step3Params name (some initCross)
        <> continueSkeleton

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "mint_declared_asset_limit"
    [ differentialPort ledger "fraud_proofs/mint_declared_asset_limit/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/mint_declared_asset_limit/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/mint_declared_asset_limit/step_02.main.spend" step02Cases
    , assertTier3Budget "FinishGrammar: Tier-3 32 KB mint (908 policies, index 900) stays < 2B CPU / < 2M MEM" step02Tier3Case 2_000_000_000 2_000_000
    , assertTier3Budget "FinishGrammar: Tier-3 16,382-item mint (index 16,381) O(1) stays < 2B CPU / < 2M MEM" step02Tier3_16382Case 2_000_000_000 2_000_000
    , differentialPort ledger "fraud_proofs/mint_declared_asset_limit/step_02.main.else" (purposeCases (step2Params threadCs))
    , differentialPort ledger "fraud_proofs/mint_declared_asset_limit/step_03.main.spend" step03Cases
    , differentialPort ledger "fraud_proofs/mint_declared_asset_limit/step_03.main.else" (purposeCases (step3Params threadCs))
    ]
