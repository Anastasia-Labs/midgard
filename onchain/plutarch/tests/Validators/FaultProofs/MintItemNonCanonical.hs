{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @mint_item_non_canonical@ (P043: @step_01@ through
@step_04@) against the Aiken build.
-}
module Validators.FaultProofs.MintItemNonCanonical (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (be, blake)
import Midgard.FaultProof.MintItemNonCanonical (
  mintItemMalformedReasonTag,
  outcomeCanonical,
  outcomeNonCanonical,
  outcomeScanning,
  outcomeUnreachable,
  scanChunkBytes,
  scanTerminal,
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
  none,
  purposeCases,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture

cat4 :: [Word8]
cat4 = [0, 0, 0, 0x2d]

step03Hash, step04Hash :: ByteString
step03Hash = scanHash
step04Hash = terminalHash

mintMalformedReason :: Integer -> Data
mintMalformedReason idx = Constr mintItemMalformedReasonTag [I idx]

wrongReason :: Data
wrongReason = Constr 30 [I 0] -- MintDeclaredAssetLimit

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

polA, polB :: ByteString
polA = hash28 0x11
polB = hash28 0x22

canonItemA, canonItemB, badZeroQtyItem, badDupAssetItem, badOrderPolItem, badHeaderItem :: ByteString
canonItemA = mintItem polA [("\x01", 1), ("\x02", -5)]
canonItemB = mintItem polB [("\x01", 2)]
badZeroQtyItem = mintItem polB [("\x01", 0)]
badDupAssetItem = mintItem polB [("\x02", 1), ("\x01", 1)]
badOrderPolItem = mintItem polA [("\x01", 1)] -- when prevPolicy = polB
badHeaderItem = "\x82\x58\x1b" <> BS.take 27 polB <> "\xa1\x41\x01\x01"

-- Multi-asset item (> 32 entries, exercises 32-entry cap in step_03)
manyEntries :: [(ByteString, Integer)]
manyEntries = [(BS.pack [fromIntegral i], 1) | i <- [0 .. 34 :: Int]]

item35 :: ByteString
item35 = mintItem polA manyEntries

chunkHashesOf :: ByteString -> [ByteString]
chunkHashesOf bs = go 0
  where
    total = BS.length bs
    c = fromInteger scanChunkBytes
    go off
      | off >= total = []
      | otherwise = blake (BS.take c (BS.drop off bs)) : go (off + c)

-- State constructors ----------------------------------------------------------

boundItemD :: Data -> Integer -> Data -> Data
boundItemD subj idx curOpt = Constr 0 [subj, I idx, curOpt]

cursorD :: Integer -> Integer -> Integer -> Integer -> ByteString -> Data
cursorD ni no io il pp = Constr 0 [I ni, I no, I io, I il, B pp]

controlD :: Integer -> Integer -> Integer -> ByteString -> Data -> Data
controlD st cu rm pp paOpt = Constr 0 [I st, I cu, I rm, B pp, paOpt]

scanStateD :: Data -> Integer -> ByteString -> Data -> Integer -> Data
scanStateD subj idx item ctrl outcome =
  Constr
    0
    [ subj
    , I idx
    , I (toInteger (BS.length item))
    , B (blake item)
    , List (B <$> chunkHashesOf item)
    , ctrl
    , I outcome
    ]

unreachableStateD :: Data -> Data
unreachableStateD subj =
  Constr
    0
    [ subj
    , I 0
    , I 0
    , B ""
    , List []
    , controlD 0 0 0 "" none
    , I outcomeUnreachable
    ]

-- Fixtures --------------------------------------------------------------------

txTwo, txMany35 :: TxFixture
txTwo = mkTxFixture baseBody {bMint = [canonItemA, badZeroQtyItem]}
txMany35 = mkTxFixture baseBody {bMint = replicate 35 canonItemA}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7e

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x74), I 43]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

-- Step 1 ----------------------------------------------------------------------

step1P :: CurrencySymbol -> [Data]
step1P thread = [B nextHash, B step04Hash, B (symbolBytes thread), B hubHash]

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      accSt idx = boundItemD (acceptedSubject txTwo.tfTxId) idx none
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc txTwo txPhasRoot none (accSt 1)
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txTwo txPhasRoot none (accSt 1)
      (txNegAcc, inclNegAcc) = acceptedBlockTx cat4 hdrAcc txTwo txPhasRoot none (accSt (-1))
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txTwo Nothing)
      (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txTwo (Just (mintMalformedReason 1)))
      (fRootWR, fMemWR) = forcedMembership forcedKey (forcedLeaf txTwo (Just wrongReason))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFR = headerDataFor emptyRoot 0 fRootR 1 10 44 155_381
      hdrFWR = headerDataFor emptyRoot 0 fRootWR 1 10 44 155_381
      (txFV, srcFV) = forcedContinueTx cat4 hdrFV fMemV none (boundItemD (forcedSubject txTwo.tfTxId forcedKeyBytes Nothing) 1 none)
      -- Forced rejection with MintItemMalformed routes to step_04 with unreachable state!
      nameFR = threadNameFor cat4 hdrFR
      subFR = forcedSubject txTwo.tfTxId forcedKeyBytes (Just (mintMalformedReason 1))
      txFR =
        emptyTx
          { inputs = [threadIn nameFR (stepDatum none)]
          , outputs = [nextOut step04Hash nameFR (stepDatum (some (unreachableStateD subFR)))]
          , signatories = [prover]
          }
      srcFR = forcedSourceArg 0 0 hdrFR fMemR
      (txFWR, srcFWR) = forcedContinueTx cat4 hdrFWR fMemWR none (unreachableStateD (forcedSubject txTwo.tfTxId forcedKeyBytes (Just wrongReason)))
      (fRootVNP, fMemVNP) = forcedMembership forcedKey (forcedLeaf txTwo (Just (Constr 46 [])))
      hdrFVNP = headerDataFor emptyRoot 0 fRootVNP 1 10 44 155_381
      subFVNP = forcedSubject txTwo.tfTxId forcedKeyBytes (Just (Constr 46 []))
      (txFVNP, srcFVNP) = forcedContinueTx cat4 hdrFVNP fMemVNP none (boundItemD subFVNP 1 none)
      (txFVNPneg, srcFVNPneg) = forcedContinueTx cat4 hdrFVNP fMemVNP none (boundItemD subFVNP (-1) none)
      mkRed src idx = Constr 1 [Constr 0 [src, I idx]]
      params = step1P threadCs
      name = threadNameFor cat4 hdrAcc
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          txDirect
          (acceptedContinueRed txTwo txPhasRoot (\s -> mkRed s 1))
   in [ spend params "AcceptedSource: direct phas item_index 1 -> step_02" Accept txDirect (mkRed (acceptedSourceArg inclDirect) 1)
      , spend params "AcceptedSource: published-chunk item_index 1 -> step_02" Accept txChunk (mkRed (acceptedSourceArg inclChunk) 1)
      , spend params "AcceptedSource: negative item_index -1 refused" Reject txNegAcc (mkRed (acceptedSourceArg inclNegAcc) (-1))
      , spend params "ForcedSource: valid leaf item_index 1 -> step_02" Accept txFV (mkRed srcFV 1)
      , spend params "ForcedSource: rejected leaf MintItemMalformed -> step_04 unreachable" Accept txFR (mkRed srcFR 99)
      , spend params "ForcedSource: rejected leaf non-MintItemMalformed refused" Reject txFWR (mkRed srcFWR 0)
      , spend params "ForcedSource: rejected leaf Phase 12 (ValueNotPreserved) routes to step_02" Accept txFVNP (mkRed srcFVNP 1)
      , spend params "ForcedSource: rejected leaf Phase 12 negative item_index refused" Reject txFVNPneg (mkRed srcFVNPneg (-1))
      , spend params "ShapeOnly: ForcedSource rejected unread item_index as bytes" (ShapeOnly "ForcedSource wrongful rejection never reads item_index and writes fixed 0") txFR (Constr 1 [Constr 0 [srcFR, B "x"]])
      ]
        <> cancelCases step1P name none
        <> continueSkeleton

-- Step 2 ----------------------------------------------------------------------

step2Params :: CurrencySymbol -> [Data]
step2Params thread = [B step03Hash, B (symbolBytes thread), B fpPolicy]

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x52
      params = step2Params threadCs
      f5Two = txTwo.tfFields !! 5
      f5Many = txMany35.tfFields !! 5
      openTwo = bodyOpening txTwo.tfCompactNormal (Constr 0 [B f5Two])
      openMany = bodyOpening txMany35.tfCompactNormal (Constr 0 [B f5Many])
      accTwo = acceptedSubject txTwo.tfTxId
      accMany = acceptedSubject txMany35.tfTxId
      mkTx inSt target outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut target name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      mkRed op i o = Constr 1 [Constr 0 [I i, I o, op]]
      -- Item 0 of txTwo -> prevPolicy ""
      outItem0 = scanStateD accTwo 0 canonItemA (controlD 0 0 0 "" none) outcomeScanning
      -- Item 1 of txTwo -> prevPolicy polA
      outItem1 = scanStateD accTwo 1 badZeroQtyItem (controlD 0 0 0 polA none) outcomeScanning
      -- Multi-batch (35 items): first 32 items loop to self, then remaining 3 go to step_03
      encA = BS.length canonItemA
      wrapperA = 2 + encA -- 40B -> 58 28 <40B> = 42B
      off32 = 2 + 32 * toInteger wrapperA -- arrayHeader 35 is 2 bytes (98 23)
      midCur35 = cursorD 32 off32 0 0 "" -- item_index=34 not yet reached at idx 32
      outMany34 = scanStateD accMany 34 canonItemA (controlD 0 0 0 polA none) outcomeScanning
      baseTx = mkTx (boundItemD accTwo 1 none) step03Hash outItem1
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress step03Hash) tx) in mkRed openTwo i o)
   in [ spend params "item 0 (no predecessor): completes -> step_03" Accept (mkTx (boundItemD accTwo 0 none) step03Hash outItem0) (mkRed openTwo 0 0)
      , spend params "item 1 (extracts predecessor policy polA): completes -> step_03" Accept baseTx (mkRed openTwo 0 0)
      , spend params "35 items: batch 1 (32 items) -> self-loop with cursor" Accept (mkTx (boundItemD accMany 34 none) ownScript (boundItemD accMany 34 (some midCur35))) (mkRed openMany 0 0)
      , spend params "35 items: batch 2 (remaining 3 items, extracts prev polA) -> step_03" Accept (mkTx (boundItemD accMany 34 (some midCur35)) step03Hash outMany34) (mkRed openMany 0 0)
      , spend params "out-of-range item_index 2 refused" Reject (mkTx (boundItemD accTwo 2 none) step03Hash outItem1) (mkRed openTwo 0 0)
      , spend params "negative item_index -1 refused" Reject (mkTx (boundItemD accTwo (-1) none) step03Hash outItem0) (mkRed openTwo 0 0)
      , spend params "ShapeOnly: Args trailing field" (ShapeOnly "only input_index, output_index and opening are read") baseTx (Constr 1 [Constr 0 [I 0, I 0, openTwo, I 7]])
      ]
        <> cancelCases step2Params name (some (boundItemD accTwo 1 none))
        <> continueSkeleton

-- Step 3 ----------------------------------------------------------------------

step3Params :: CurrencySymbol -> [Data]
step3Params thread = [B step04Hash, B (symbolBytes thread)]

step03Cases :: [Case]
step03Cases =
  let name = BS.pack cat4 <> hash28 0x53
      params = step3Params threadCs
      accSub = acceptedSubject txTwo.tfTxId
      mkTx inSt target outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut target name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      mkRed win i o = Constr 1 [Constr 0 [I i, I o, B win]]
      -- Canonical item A: header (stage 0 -> 1, cursor 32, rem 2), then assets (2 entries -> terminal)
      stA0 = scanStateD accSub 0 canonItemA (controlD 0 0 0 "" none) outcomeScanning
      stA1 = scanStateD accSub 0 canonItemA (controlD 1 32 2 "" none) outcomeScanning
      stADone = scanStateD accSub 0 canonItemA (controlD scanTerminal (toInteger (BS.length canonItemA)) 0 "" (some (B "\x02"))) outcomeCanonical
      -- 35-entry item: header (32 -> 33, rem 35), batch 1 (32 entries -> rem 3, cursor 33 + 32*3 = 129, prev 0x1f), batch 2 (3 entries -> terminal)
      st35_0 = scanStateD accSub 0 item35 (controlD 0 0 0 "" none) outcomeScanning
      st35_1 = scanStateD accSub 0 item35 (controlD 1 33 35 "" none) outcomeScanning
      st35_mid = scanStateD accSub 0 item35 (controlD 1 129 3 "" (some (B "\x1f"))) outcomeScanning
      st35_done = scanStateD accSub 0 item35 (controlD scanTerminal (toInteger (BS.length item35)) 0 "" (some (B "\x22"))) outcomeCanonical
      -- Non-canonical cases
      stBadHdr = scanStateD accSub 1 badHeaderItem (controlD 0 0 0 polA none) outcomeScanning
      stBadHdrNC = scanStateD accSub 1 badHeaderItem (controlD 0 0 0 polA none) outcomeNonCanonical
      stBadPolOrd = scanStateD accSub 1 badOrderPolItem (controlD 0 0 0 polB none) outcomeScanning
      stBadPolOrdNC = scanStateD accSub 1 badOrderPolItem (controlD 0 0 0 polB none) outcomeNonCanonical
      stZeroQty1 = scanStateD accSub 1 badZeroQtyItem (controlD 1 32 1 polA none) outcomeScanning
      stZeroQtyNC = scanStateD accSub 1 badZeroQtyItem (controlD 1 32 1 polA none) outcomeNonCanonical
      stDupAsset1 = scanStateD accSub 1 badDupAssetItem (controlD 1 32 2 polA none) outcomeScanning
      stDupAssetNC = scanStateD accSub 1 badDupAssetItem (controlD 1 32 2 polA none) outcomeNonCanonical
      -- Cursor == itemLength (unread window -> non-canonical)
      stAtEnd = scanStateD accSub 0 canonItemA (controlD 1 (toInteger (BS.length canonItemA)) 1 "" none) outcomeScanning
      stAtEndNC = scanStateD accSub 0 canonItemA (controlD 1 (toInteger (BS.length canonItemA)) 1 "" none) outcomeNonCanonical
      baseTx = mkTx stA0 ownScript stA1
      exitBaseTx = mkTx stA1 step04Hash stADone
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          exitBaseTx
          (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress step04Hash) tx) in mkRed canonItemA i o)
   in [ spend params "header: valid policy -> stage 1 self-loop" Accept baseTx (mkRed canonItemA 0 0)
      , spend params "assets: 2 canonical entries -> canonical outcome to step_04" Accept (mkTx stA1 step04Hash stADone) (mkRed canonItemA 0 0)
      , spend params "35 assets: header -> stage 1" Accept (mkTx st35_0 ownScript st35_1) (mkRed item35 0 0)
      , spend params "35 assets: batch 1 stops at 32 entries -> self-loop" Accept (mkTx st35_1 ownScript st35_mid) (mkRed item35 0 0)
      , spend params "35 assets: batch 2 finishes remaining 3 entries -> step_04 canonical" Accept (mkTx st35_mid step04Hash st35_done) (mkRed item35 0 0)
      , spend params "non-canonical: malformed 27B policy header -> step_04 non-canonical" Accept (mkTx stBadHdr step04Hash stBadHdrNC) (mkRed badHeaderItem 0 0)
      , spend params "non-canonical: descending policy order (polA after polB) -> step_04 non-canonical" Accept (mkTx stBadPolOrd step04Hash stBadPolOrdNC) (mkRed badOrderPolItem 0 0)
      , spend params "non-canonical: zero quantity -> step_04 non-canonical" Accept (mkTx stZeroQty1 step04Hash stZeroQtyNC) (mkRed badZeroQtyItem 0 0)
      , spend params "non-canonical: descending asset names -> step_04 non-canonical" Accept (mkTx stDupAsset1 step04Hash stDupAssetNC) (mkRed badDupAssetItem 0 0)
      , spend params "non-canonical: cursor == item_length skips window -> step_04 non-canonical" Accept (mkTx stAtEnd step04Hash stAtEndNC) (mkRed "" 0 0)
      , spend params "wrong window hash refused" Reject (mkTx stA0 ownScript stA1) (mkRed canonItemB 0 0)
      , spend params "already terminal state refused" Reject (mkTx stADone step04Hash stADone) (mkRed canonItemA 0 0)
      , spend params "ShapeOnly: cursor == item_length unread non-bytes window" (ShapeOnly "when cursor == item_length window is never read and reaches no output") (mkTx stAtEnd step04Hash stAtEndNC) (Constr 1 [Constr 0 [I 0, I 0, I 7]])
      ]
        <> cancelCases step3Params name (some stA0)
        <> continueSkeleton

-- Step 4 ----------------------------------------------------------------------

step4Params :: Roles -> [Data]
step4Params r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy)]

step04Cases :: [Case]
step04Cases =
  let name = BS.pack cat4 <> hash28 0x54
      accSub = acceptedSubject txTwo.tfTxId
      frcValidSub = forcedSubject txTwo.tfTxId forcedKeyBytes Nothing
      frcRejSub = forcedSubject txTwo.tfTxId forcedKeyBytes (Just (mintMalformedReason 0))
      stAccNC = scanStateD accSub 1 badZeroQtyItem (controlD 1 32 1 polA none) outcomeNonCanonical
      stAccCan = scanStateD accSub 0 canonItemA (controlD scanTerminal (toInteger (BS.length canonItemA)) 0 "" (some (B "\x02"))) outcomeCanonical
      stFrcValNC = scanStateD frcValidSub 1 badZeroQtyItem (controlD 1 32 1 polA none) outcomeNonCanonical
      stFrcRejUnreach = unreachableStateD frcRejSub
      stAccUnreach = unreachableStateD accSub
      stScanning = scanStateD accSub 0 canonItemA (controlD 0 0 0 "" none) outcomeScanning
      -- Compound-fault Direction B cases (Phase 8 MintItemNonCanonical convicts Phase 9..12)
      frcRejPhase9 = forcedSubject txTwo.tfTxId forcedKeyBytes (Just (Constr 35 [I 0, I 0]))
      frcRejPhase12 = forcedSubject txTwo.tfTxId forcedKeyBytes (Just (Constr 46 []))
      frcRejPhase8 = forcedSubject txTwo.tfTxId forcedKeyBytes (Just (Constr 25 [I 0]))
      frcRejPhase2 = forcedSubject txTwo.tfTxId forcedKeyBytes (Just (Constr 6 []))
      frcRejNetId = forcedSubject txTwo.tfTxId forcedKeyBytes (Just (Constr 5 []))
      stFrcPhase12NC = scanStateD frcRejPhase12 1 badZeroQtyItem (controlD 1 32 1 polA none) outcomeNonCanonical
      stFrcPhase9NC = scanStateD frcRejPhase9 1 badZeroQtyItem (controlD 1 32 1 polA none) outcomeNonCanonical
      stFrcPhase12Can = scanStateD frcRejPhase12 0 canonItemA (controlD scanTerminal (toInteger (BS.length canonItemA)) 0 "" (some (B "\x02"))) outcomeCanonical
      stFrcPhase8NC = scanStateD frcRejPhase8 1 badZeroQtyItem (controlD 1 32 1 polA none) outcomeNonCanonical
      stFrcPhase2NC = scanStateD frcRejPhase2 1 badZeroQtyItem (controlD 1 32 1 polA none) outcomeNonCanonical
      stFrcNetIdNC = scanStateD frcRejNetId 1 badZeroQtyItem (controlD 1 32 1 polA none) outcomeNonCanonical
      closing =
        Closing
          { parameters = step4Params
          , threadName = name
          , established =
              [ ("accepted + non-canonical convicts", stAccNC)
              , ("forced valid + non-canonical convicts", stFrcValNC)
              , ("forced rejection + outcome_unreachable convicts", stFrcRejUnreach)
              , ("compound Direction B: Phase 12 ValueNotPreserved + non-canonical convicts", stFrcPhase12NC)
              , ("compound Direction B: Phase 9 + non-canonical convicts", stFrcPhase9NC)
              ]
          , refused =
              [ ("accepted + canonical refused", stAccCan)
              , ("accepted + outcome_unreachable refused", stAccUnreach)
              , ("outcome_scanning refused", stScanning)
              , ("compound Direction B: Phase 12 ValueNotPreserved + canonical refused", stFrcPhase12Can)
              , ("compound Direction B: Phase 8 OutputNonCanonical + non-canonical refused", stFrcPhase8NC)
              , ("compound Direction B: Phase 2 FeeBelowMinimum + non-canonical refused", stFrcPhase2NC)
              , ("compound Direction B: NetworkIdMismatch + non-canonical refused", stFrcNetIdNC)
              ]
          }
   in finalizeCases closing
        <> cancelCases (\t -> step4Params roles {threadPolicy = t}) name (some stAccNC)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "mint_item_non_canonical"
    [ differentialPort ledger "fraud_proofs/mint_item_non_canonical/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/mint_item_non_canonical/step_01.main.else" (purposeCases (step1P threadCs))
    , differentialPort ledger "fraud_proofs/mint_item_non_canonical/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/mint_item_non_canonical/step_02.main.else" (purposeCases (step2Params threadCs))
    , differentialPort ledger "fraud_proofs/mint_item_non_canonical/step_03.main.spend" step03Cases
    , differentialPort ledger "fraud_proofs/mint_item_non_canonical/step_03.main.else" (purposeCases (step3Params threadCs))
    , differentialPort ledger "fraud_proofs/mint_item_non_canonical/step_04.main.spend" step04Cases
    , differentialPort ledger "fraud_proofs/mint_item_non_canonical/step_04.main.else" (purposeCases (step4Params roles))
    ]
