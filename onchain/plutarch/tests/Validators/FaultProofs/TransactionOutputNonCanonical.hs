{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @transaction_output_non_canonical@ (P062:
@step_01@, @step_02@, @step_03@, @step_03_datum@, @step_04@) against the
Aiken build.
-}
module Validators.FaultProofs.TransactionOutputNonCanonical (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (blake, encItem)
import Midgard.Env (preprodTesting)
import Midgard.FaultProof.TransactionOutputNonCanonical (
  maxOutputBytes,
  outcomeAbsent,
  outcomeCanonical,
  outcomeNonCanonical,
  outcomeScanning,
  outputNonCanonicalReasonTag,
  scanChunkBytes,
 )
import Midgard.Scripts (scripts)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated)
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

-- Protocol identity & compiled scripts ----------------------------------------

-- | Protocol category id for @transactionOutputNonCanonical@ (@00000029@).
cat4 :: [Word8]
cat4 = [0, 0, 0, 0x29]

step03Hash, step03DatumHash, step04Hash :: ByteString
step03Hash = scanHash
step03DatumHash = hash28 0x56
step04Hash = terminalHash

nonCanonReason :: Integer -> Data
nonCanonReason idx = Constr outputNonCanonicalReasonTag [I idx]

wrongReason :: Data
wrongReason = Constr 1 [I 2, I 0] -- FieldItemWidthIllegal { 2, 0 }

-- Output & scan-control fixtures ----------------------------------------------

canonicalOutput :: ByteString
canonicalOutput =
  hex "a200581d601111111111111111111111111111111111111111111111111111111101821a004c4b40a0"

malformedOutput :: ByteString
malformedOutput =
  hex "b80200581d6011111111111111111111111111111111111111111111111111111101821a004c4b40a0"

canonicalAddr :: ByteString
canonicalAddr = hex "6011111111111111111111111111111111111111111111111111111111"

multiAssetAddr :: ByteString
multiAssetAddr = hex "6047474747474747474747474747474747474747474747474747474747"

-- | Canonical 3-entry output carrying @datumBytes@ under key 2.
datumOutput :: ByteString -> ByteString
datumOutput datumBytes =
  "\xa3" <> BS.drop 1 canonicalOutput <> "\x02" <> encItem datumBytes

-- | Offset of the datum payload bytes inside @datumOutput datumBytes@.
datumOffsetOf :: ByteString -> Integer
datumOffsetOf datumBytes =
  let itemLen = BS.length datumBytes
      headLen
        | itemLen < 24 = 1
        | itemLen < 256 = 2
        | otherwise = 3
   in 42 + headLen

-- | Multi-asset fixtures from @rule.test.ak@.
repeatedPolicyOutput, repeatedAssetOutput, distinctAscendingOutput :: ByteString
repeatedPolicyOutput =
  hex "a200581d604747474747474747474747474747474747474747474747474747474701821a001e8480a2581c11111111111111111111111111111111111111111111111111110001a1410101581c11111111111111111111111111111111111111111111111111110001a1410201"
repeatedAssetOutput =
  hex "a200581d604747474747474747474747474747474747474747474747474747474701821a001e8480a1581c11111111111111111111111111111111111111111111111111110001a2410101410102"
distinctAscendingOutput =
  hex "a200581d604747474747474747474747474747474747474747474747474747474701821a001e8480a2581c11111111111111111111111111111111111111111111111111110001a2410101410202581c11111111111111111111111111111111111111111111111111110002a1410201"

policy1, policy2 :: ByteString
policy1 = hex "11111111111111111111111111111111111111111111111111110001"
policy2 = hex "11111111111111111111111111111111111111111111111111110002"

assetLeaf :: ByteString -> ByteString -> ByteString
assetLeaf pol rawNameQty = blake ("MidgardLedgerOutputAssetLeafV1\x83\x58\x1c" <> pol <> rawNameQty)

branchHash :: ByteString -> ByteString -> ByteString
branchHash l r = blake ("MidgardValidationMerkleBranchV1" <> l <> r)

chunkHashesOf :: ByteString -> [ByteString]
chunkHashesOf bs = go 0
  where
    total = BS.length bs
    c = fromInteger scanChunkBytes
    go off
      | off >= total = []
      | otherwise = blake (BS.take c (BS.drop off bs)) : go (off + c)

-- | 23-field @LedgerOutputScanControlV1@.
data Ctrl = Ctrl
  { cVersion :: Integer
  , cStage :: Integer
  , cCursor :: Integer
  , cEntries :: Integer
  , cOptCount :: Integer
  , cAddr :: ByteString
  , cCoin :: Integer
  , cValSize :: Integer
  , cPolRem :: Integer
  , cAssetRem :: Integer
  , cPolAssetCur :: Integer
  , cPrevPol :: ByteString
  , cCurrPol :: ByteString
  , cPrevAsset :: ByteString
  , cAssetCount :: Integer
  , cPeaks :: [(Integer, ByteString)]
  , cDatumOff :: Integer
  , cDatumLen :: Integer
  , cPayRem :: Integer
  , cRefLang :: Integer
  , cRefItemOff :: Integer
  , cRefOff :: Integer
  , cRefLen :: Integer
  }

initCtrl :: Ctrl
initCtrl =
  Ctrl
    { cVersion = 1
    , cStage = 0
    , cCursor = 0
    , cEntries = 0
    , cOptCount = 0
    , cAddr = ""
    , cCoin = 0
    , cValSize = 0
    , cPolRem = 0
    , cAssetRem = 0
    , cPolAssetCur = 0
    , cPrevPol = ""
    , cCurrPol = ""
    , cPrevAsset = ""
    , cAssetCount = 0
    , cPeaks = []
    , cDatumOff = -1
    , cDatumLen = 0
    , cPayRem = 0
    , cRefLang = -1
    , cRefItemOff = -1
    , cRefOff = -1
    , cRefLen = 0
    }

ctrlData :: Ctrl -> Data
ctrlData c =
  Constr
    0
    [ I c.cVersion
    , I c.cStage
    , I c.cCursor
    , I c.cEntries
    , I c.cOptCount
    , B c.cAddr
    , I c.cCoin
    , I c.cValSize
    , I c.cPolRem
    , I c.cAssetRem
    , I c.cPolAssetCur
    , B c.cPrevPol
    , B c.cCurrPol
    , B c.cPrevAsset
    , I c.cAssetCount
    , List [Constr 0 [I h, B d] | (h, d) <- c.cPeaks]
    , I c.cDatumOff
    , I c.cDatumLen
    , I c.cPayRem
    , I c.cRefLang
    , I c.cRefItemOff
    , I c.cRefOff
    , I c.cRefLen
    ]

boundOutput :: Data -> Integer -> Data
boundOutput subject idx = Constr 0 [subject, I idx]

scanState :: Data -> Integer -> ByteString -> Ctrl -> Integer -> Data
scanState subject idx item ctrl outcome =
  Constr
    0
    [ subject
    , I idx
    , I (toInteger (BS.length item))
    , B (blake item)
    , List (B <$> chunkHashesOf item)
    , ctrlData ctrl
    , I outcome
    ]

rawScanState :: Data -> Integer -> Integer -> ByteString -> [ByteString] -> Ctrl -> Integer -> Data
rawScanState subject idx len itemHash chunks ctrl outcome =
  Constr
    0
    [ subject
    , I idx
    , I len
    , B itemHash
    , List (B <$> chunks)
    , ctrlData ctrl
    , I outcome
    ]

absentState :: Data -> Integer -> Data
absentState subject idx =
  Constr 0 [subject, I idx, I 0, B "", List [], ctrlData initCtrl, I outcomeAbsent]

datumScanState :: Data -> Integer -> ByteString -> Data
datumScanState scan cursor root = Constr 0 [scan, I cursor, B root]

stackRoot :: [Data] -> ByteString -> ByteString
stackRoot [] tailRoot = tailRoot
stackRoot (f : fs) tailRoot = blake (serialise f <> stackRoot fs tailRoot)

listFrame :: Bool -> Data
listFrame started = Constr 0 [boolD started]

mapFrame :: Integer -> Data
mapFrame remaining = Constr 1 [I remaining]

-- Control checkpoints for canonicalOutput (41B) and datumOutput --------------

canonAfterReq, canonAfterVal, canonTerminal :: Ctrl
canonAfterReq = initCtrl {cStage = 1, cCursor = 33, cEntries = 2, cAddr = canonicalAddr}
canonAfterVal = canonAfterReq {cStage = 4, cCursor = 41, cCoin = 5_000_000, cValSize = 5}
canonTerminal = canonAfterVal {cStage = 7}

datumAfterReq, datumAfterVal :: Ctrl
datumAfterReq = initCtrl {cStage = 1, cCursor = 33, cEntries = 3, cAddr = canonicalAddr}
datumAfterVal = datumAfterReq {cStage = 4, cCursor = 41, cCoin = 5_000_000, cValSize = 5}

datumAfterKey2 :: ByteString -> Ctrl
datumAfterKey2 datumBytes =
  let dOff = datumOffsetOf datumBytes
      dLen = toInteger (BS.length datumBytes)
   in datumAfterVal
        { cStage = 5
        , cCursor = dOff
        , cOptCount = 1
        , cDatumOff = dOff
        , cDatumLen = dLen
        , cPayRem = dLen
        }

datumBeforeFinish :: ByteString -> Ctrl
datumBeforeFinish datumBytes =
  let dOff = datumOffsetOf datumBytes
      dLen = toInteger (BS.length datumBytes)
   in datumAfterVal
        { cStage = 4
        , cCursor = dOff + dLen
        , cOptCount = 1
        , cDatumOff = dOff
        , cDatumLen = dLen
        , cPayRem = 0
        }

datumEnvelopeTerminal :: ByteString -> Ctrl
datumEnvelopeTerminal datumBytes = (datumBeforeFinish datumBytes) {cStage = 7}

-- Shared subjects & transaction fixtures --------------------------------------

txBasic, txBasicNet1 :: TxFixture
txBasic = mkTxFixture baseBody {bOutputs = [canonicalOutput, datumOutput (hex "d8799f0102ff")]}
txBasicNet1 = mkTxFixture baseBody {bNetworkId = 1, bOutputs = [canonicalOutput, datumOutput (hex "d8799f0102ff")]}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7e

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x74), I 17]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

accSub, forValidSub, forRejSub :: Data
accSub = acceptedSubject txBasic.tfTxId
forValidSub = forcedSubject txBasic.tfTxId forcedKeyBytes Nothing
forRejSub = forcedSubject txBasic.tfTxId forcedKeyBytes (Just (nonCanonReason 0))

forRejAt :: Integer -> Data
forRejAt idx = forcedSubject txBasic.tfTxId forcedKeyBytes (Just (nonCanonReason idx))

-- Step 01 cases ---------------------------------------------------------------

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      accSt idx = boundOutput (acceptedSubject txBasic.tfTxId) idx
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc txBasic txPhasRoot none (accSt 0)
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txBasic txPhasRoot none (accSt 0)
      (txNegAcc, inclNegAcc) = acceptedBlockTx cat4 hdrAcc txBasic txPhasRoot none (accSt (-1))
      (txBadState, _) = acceptedBlockTx cat4 hdrAcc txBasic txPhasRoot none (accSt 1)
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txBasic Nothing)
      (fRootR1, fMemR1) = forcedMembership forcedKey (forcedLeaf txBasic (Just (nonCanonReason 1)))
      (fRootRNeg, fMemRNeg) = forcedMembership forcedKey (forcedLeaf txBasic (Just (nonCanonReason (-1))))
      (fRootWR, fMemWR) = forcedMembership forcedKey (forcedLeaf txBasic (Just wrongReason))
      (fRootRefScr0, fMemRefScr0) = forcedMembership forcedKey (forcedLeaf txBasic (Just (Constr 26 [I 0])))
      (fRootPlutusOut, fMemPlutusOut) = forcedMembership forcedKey (forcedLeaf txBasic (Just (Constr 48 [I 1, I 0, I 1])))
      (fRootNetOut, fMemNetOut) = forcedMembership forcedKey (forcedLeaf txBasic (Just (Constr 5 [])))
      (fRootNetBody, fMemNetBody) = forcedMembership forcedKey (forcedLeaf txBasicNet1 (Just (Constr 5 [])))
      (fRootUnused, fMemUnused) = forcedMembership forcedKey (forcedLeaf txBasic (Just (Constr 34 [I 0])))
      (fRootP12, fMemP12) = forcedMembership forcedKey (forcedLeaf txBasic (Just (Constr 46 [])))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFR1 = headerDataFor emptyRoot 0 fRootR1 1 10 44 155_381
      hdrFRNeg = headerDataFor emptyRoot 0 fRootRNeg 1 10 44 155_381
      hdrFWR = headerDataFor emptyRoot 0 fRootWR 1 10 44 155_381
      hdrFRefScr0 = headerDataFor emptyRoot 0 fRootRefScr0 1 10 44 155_381
      hdrFPlutusOut = headerDataFor emptyRoot 0 fRootPlutusOut 1 10 44 155_381
      hdrFNetOut = headerDataFor emptyRoot 0 fRootNetOut 1 10 44 155_381
      hdrFNetBody = headerDataFor emptyRoot 0 fRootNetBody 1 10 44 155_381
      hdrFUnused = headerDataFor emptyRoot 0 fRootUnused 1 10 44 155_381
      hdrFP12 = headerDataFor emptyRoot 0 fRootP12 1 10 44 155_381
      (txFV, srcFV) = forcedContinueTx cat4 hdrFV fMemV none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes Nothing) 0)
      (txFVNeg, srcFVNeg) = forcedContinueTx cat4 hdrFV fMemV none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes Nothing) (-1))
      (txFR1, srcFR1) = forcedContinueTx cat4 hdrFR1 fMemR1 none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (nonCanonReason 1))) 1)
      (txFRNeg, srcFRNeg) = forcedContinueTx cat4 hdrFRNeg fMemRNeg none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (nonCanonReason (-1)))) (-1))
      (txFREarlierIdx, _) = forcedContinueTx cat4 hdrFR1 fMemR1 none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (nonCanonReason 1))) 0)
      (txFRLaterIdx, _) = forcedContinueTx cat4 hdrFR1 fMemR1 none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (nonCanonReason 1))) 2)
      (txFWR, srcFWR) = forcedContinueTx cat4 hdrFWR fMemWR none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes (Just wrongReason)) 0)
      (txFRefScr0, srcFRefScr0) = forcedContinueTx cat4 hdrFRefScr0 fMemRefScr0 none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 26 [I 0]))) 0)
      (txFPlutusOut, srcFPlutusOut) = forcedContinueTx cat4 hdrFPlutusOut fMemPlutusOut none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 48 [I 1, I 0, I 1]))) 0)
      (txFNetOut0, srcFNetOut0) = forcedContinueTx cat4 hdrFNetOut fMemNetOut none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 5 []))) 0)
      (txFNetOut1, _) = forcedContinueTx cat4 hdrFNetOut fMemNetOut none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 5 []))) 1)
      (txFNetBody0, srcFNetBody0) = forcedContinueTx cat4 hdrFNetBody fMemNetBody none (boundOutput (forcedSubject txBasicNet1.tfTxId forcedKeyBytes (Just (Constr 5 []))) 0)
      (txFUnused, srcFUnused) = forcedContinueTx cat4 hdrFUnused fMemUnused none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 34 [I 0]))) 1)
      (txFP12, srcFP12) = forcedContinueTx cat4 hdrFP12 fMemP12 none (boundOutput (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 46 []))) 1)
      contRed s idx = Constr 1 [Constr 0 [s, I idx]]
      nameAcc = threadNameFor cat4 hdrAcc
      params = step1Params threadCs
      continueSkeleton =
        continueCases "continue" params threadCs nameAcc txDirect (acceptedContinueRed txBasic txPhasRoot (\s -> contRed s 0))
   in [ spend params "AcceptedSource: direct phas output_index 0" Accept txDirect (contRed (acceptedSourceArg inclDirect) 0)
      , spend params "AcceptedSource: published-chunk output_index 0" Accept txChunk (contRed (acceptedSourceArg inclChunk) 0)
      , spend params "AcceptedSource: negative output_index -1 refused" Reject txNegAcc (contRed (acceptedSourceArg inclNegAcc) (-1))
      , spend params "AcceptedSource: mismatched bound output_index in next_state" Reject txBadState (contRed (acceptedSourceArg inclDirect) 0)
      , spend params "ForcedSource: valid leaf output_index 0" Accept txFV (contRed srcFV 0)
      , spend params "ForcedSource: valid leaf negative output_index -1 refused" Reject txFVNeg (contRed srcFVNeg (-1))
      , spend params "ForcedSource: rejected leaf matching OutputNonCanonical 1" Accept txFR1 (contRed srcFR1 1)
      , spend params "ForcedSource: rejected leaf negative OutputNonCanonical -1 binds" Accept txFRNeg (contRed srcFRNeg (-1))
      , spend params "ForcedSource: compound fault output_index 0 precedes OutputNonCanonical 1" Accept txFREarlierIdx (contRed srcFR1 0)
      , spend params "ForcedSource: later output_index 2 vs OutputNonCanonical 1 refused" Reject txFRLaterIdx (contRed srcFR1 2)
      , spend params "ForcedSource: compound fault precedes OutputRefScriptMalformed 0" Accept txFRefScr0 (contRed srcFRefScr0 0)
      , spend params "ForcedSource: compound fault precedes PlutusScriptUndecodable (1,0,1)" Accept txFPlutusOut (contRed srcFPlutusOut 0)
      , spend params "ForcedSource: compound fault output 0 precedes output NetworkIdMismatch" Accept txFNetOut0 (contRed srcFNetOut0 0)
      , spend params "ForcedSource: output 1 vs output NetworkIdMismatch refused" Reject txFNetOut1 (contRed srcFNetOut0 1)
      , spend params "ForcedSource: Phase 2 body NetworkIdMismatch refused" Reject txFNetBody0 (contRed srcFNetBody0 0)
      , spend params "ForcedSource: compound fault precedes UnusedRedeemer 0" Accept txFUnused (contRed srcFUnused 1)
      , spend params "ForcedSource: compound fault precedes Phase 12 ValueNotPreserved" Accept txFP12 (contRed srcFP12 1)
      , spend params "ForcedSource: wrong rejection reason refused" Reject txFWR (contRed srcFWR 0)
      , spend
          params
          "AcceptedSource: Args with third field"
          (ShapeOnly "source and output_index are read and bound into BoundOutputV1; the trailing field is unread and reaches no output")
          txDirect
          (Constr 1 [Constr 0 [acceptedSourceArg inclDirect, I 0, I 9]])
      , spend
          params
          "ForcedSource: Args under constructor 1"
          (ShapeOnly "Args is a one-constructor record with no arm to select; source and output_index are read and checked as before")
          txFR1
          (Constr 1 [Constr 1 [srcFR1, I 1]])
      ]
        <> cancelCases step1Params nameAcc none
        <> continueSkeleton

-- Step 02 cases ---------------------------------------------------------------

step2Params :: CurrencySymbol -> [Data]
step2Params thread = [B step03Hash, B step04Hash, B (symbolBytes thread), B fpPolicy, B grammarPolicy]

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x5a
      params = step2Params threadCs
      mkRed inIdx outIdx opening gramOpt absent =
        Constr 1 [Constr 0 [I inIdx, I outIdx, opening, gramOpt, boolD absent]]
      mkTx inSt outTarget outSt refs =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , referenceInputs = refs
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      run label expect inSt outTarget outSt refs opening gramOpt absent =
        let tx = mkTx inSt outTarget outSt refs
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress outTarget) tx) opening gramOpt absent)
      -- Basic 2-output transaction: output 0 canonical (41B), output 1 datumOutput
      out0 = canonicalOutput
      out1 = datumOutput (hex "d8799f0102ff")
      openNorm = bodyOpening txBasic.tfCompactNormal (Constr 0 [B (txBasic.tfFields !! 2)])
      openForc = bodyOpening txBasic.tfCompactForced (Constr 0 [B (txBasic.tfFields !! 2)])
      gramRefIn = TxInInfo grammarRef (grammarCertOut txBasic.tfTxId 2 [out0, out1])
      wrongFieldGramRefIn = TxInInfo grammarRef (grammarCertOut txBasic.tfTxId 5 [out0, out1])
      wrongTxGramRefIn = TxInInfo grammarRef (grammarCertOut (bytes 32 0xee) 2 [out0, out1])
      -- Boundary output sizes: 0B, 4095B (1 chunk), 4200B (2 chunks), 16384B (max, 5 chunks), 16385B (over max)
      mkSizeTx item =
        let tf = mkTxFixture baseBody {bOutputs = [item]}
            sub = acceptedSubject tf.tfTxId
            op = bodyOpening tf.tfCompactNormal (Constr 0 [B (tf.tfFields !! 2)])
         in (sub, op, scanState sub 0 item initCtrl outcomeScanning)
      item0 = ""
      item4095 = BS.replicate 4095 0xaa
      item4200 = BS.replicate 4200 0xbb
      item16384 = BS.replicate (fromInteger maxOutputBytes) 0xcc
      item16385 = BS.replicate (fromInteger maxOutputBytes + 1) 0xdd
      (sub0, op0, st0) = mkSizeTx item0
      (sub4095, op4095, st4095) = mkSizeTx item4095
      (sub4200, op4200, st4200) = mkSizeTx item4200
      (sub16384, op16384, st16384) = mkSizeTx item16384
      (sub16385, op16385, st16385) = mkSizeTx item16385
      inAcc0 = boundOutput accSub 0
      outScanAcc0 = scanState accSub 0 out0 initCtrl outcomeScanning
      forgedLenScan = rawScanState accSub 0 (toInteger (BS.length out0) + 1) (blake out0) (chunkHashesOf out0) initCtrl outcomeScanning
      forgedChunkScan = rawScanState accSub 0 (toInteger (BS.length out0)) (blake out0) [bytes 32 0xff] initCtrl outcomeScanning
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          (mkTx inAcc0 step03Hash outScanAcc0 [])
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress step03Hash) tx)
             in mkRed i o openNorm none False
          )
      shapeTx = mkTx inAcc0 step03Hash outScanAcc0 []
   in [ run "accepted: index 0 direct -> step_03" Accept inAcc0 step03Hash outScanAcc0 [] openNorm none False
      , run "accepted: index 0 grammar cert -> step_03" Accept inAcc0 step03Hash outScanAcc0 [gramRefIn] openNorm (some (I 0)) False
      , run "forced rejection: index 1 direct -> step_03" Accept (boundOutput (forRejAt 1) 1) step03Hash (scanState (forRejAt 1) 1 out1 initCtrl outcomeScanning) [] openForc none False
      , run "empty 0-byte item -> step_03 (0 chunk hashes)" Accept (boundOutput sub0 0) step03Hash st0 [] op0 none False
      , run "exact 4095-byte item -> step_03 (1 chunk hash)" Accept (boundOutput sub4095 0) step03Hash st4095 [] op4095 none False
      , run "multi-chunk 4200-byte item -> step_03 (2 chunk hashes)" Accept (boundOutput sub4200 0) step03Hash st4200 [] op4200 none False
      , run "max 16384-byte item -> step_03 (5 chunk hashes)" Accept (boundOutput sub16384 0) step03Hash st16384 [] op16384 none False
      , run "over-max 16385-byte item refused" Reject (boundOutput sub16385 0) step03Hash st16385 [] op16385 none False
      , run "out-of-range coordinate with coordinate_absent=False refused" Reject (boundOutput accSub 2) step03Hash (scanState accSub 2 out0 initCtrl outcomeScanning) [] openNorm none False
      , run "substituted field bytes refused" Reject inAcc0 step03Hash (scanState accSub 0 malformedOutput initCtrl outcomeScanning) [] (bodyOpening txBasic.tfCompactNormal (Constr 0 [B (txBasic.tfFields !! 0)])) none False
      , run "forged item_length in next_state refused" Reject inAcc0 step03Hash forgedLenScan [] openNorm none False
      , run "forged chunk_hashes in next_state refused" Reject inAcc0 step03Hash forgedChunkScan [] openNorm none False
      , run "wrong successor (step_04 instead of step_03) refused" Reject inAcc0 step04Hash outScanAcc0 [] openNorm none False
      , run "grammar cert for wrong field index 5 refused" Reject inAcc0 step03Hash outScanAcc0 [wrongFieldGramRefIn] openNorm (some (I 0)) False
      , run "grammar cert for wrong tx_id refused" Reject inAcc0 step03Hash outScanAcc0 [wrongTxGramRefIn] openNorm (some (I 0)) False
      , -- Coordinate absent route
        run "forced rejection: negative -1 short-circuits -> step_04" Accept (boundOutput (forRejAt (-1)) (-1)) step04Hash (absentState (forRejAt (-1)) (-1)) [] (Constr 0 [B "", Constr 0 [B ""]]) none True
      , run "forced rejection: index == count (2) direct -> step_04" Accept (boundOutput (forRejAt 2) 2) step04Hash (absentState (forRejAt 2) 2) [] openForc none True
      , run "forced rejection: huge index > count direct -> step_04" Accept (boundOutput (forRejAt 9_223_372_036_854_775_808) 9_223_372_036_854_775_808) step04Hash (absentState (forRejAt 9_223_372_036_854_775_808) 9_223_372_036_854_775_808) [] openForc none True
      , run "forced rejection: index == count (2) grammar cert -> step_04" Accept (boundOutput (forRejAt 2) 2) step04Hash (absentState (forRejAt 2) 2) [gramRefIn] openForc (some (I 0)) True
      , run "accepted: index == count (2) routes absent to step_04" Accept (boundOutput accSub 2) step04Hash (absentState accSub 2) [] openNorm none True
      , run "coordinate_absent=True on in-range index 1 (direct) refused" Reject (boundOutput (forRejAt 1) 1) step04Hash (absentState (forRejAt 1) 1) [] openForc none True
      , run "coordinate_absent=True on in-range index 1 (grammar cert) refused" Reject (boundOutput (forRejAt 1) 1) step04Hash (absentState (forRejAt 1) 1) [gramRefIn] openForc (some (I 0)) True
      , run "absent output sent to step_03 instead of step_04 refused" Reject (boundOutput (forRejAt 2) 2) step03Hash (absentState (forRejAt 2) 2) [] openForc none True
      , run "absent output with outcome 0 instead of 3 refused" Reject (boundOutput (forRejAt 2) 2) step04Hash (rawScanState (forRejAt 2) 2 0 "" [] initCtrl outcomeScanning) [] openForc none True
      , -- ShapeOnly cases
        spend
          params
          "Args with sixth field"
          (ShapeOnly "the five step-02 arguments are read and checked as before; the trailing field is unread and reaches no output")
          shapeTx
          (Constr 1 [Constr 0 [I 0, I 0, openNorm, none, boolD False, I 9]])
      , spend
          params
          "Args under constructor 1"
          (ShapeOnly "Args is a one-constructor record with no arm to select; all five fields are read and checked as before")
          shapeTx
          (Constr 1 [Constr 1 [I 0, I 0, openNorm, none, boolD False]])
      ]
        <> cancelCases step2Params name (some inAcc0)
        <> continueSkeleton

-- Step 03 cases ---------------------------------------------------------------

step3Params :: CurrencySymbol -> [Data]
step3Params thread = [B step03DatumHash, B step04Hash, B (symbolBytes thread)]

step03Cases :: [Case]
step03Cases =
  let name = BS.pack cat4 <> hash28 0x5b
      params = step3Params threadCs
      mkRed inIdx outIdx win = Constr 1 [Constr 0 [I inIdx, I outIdx, B win]]
      mkTx inSt outTarget outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      run label expect inSt outTarget outSt win =
        let tx = mkTx inSt outTarget outSt
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress outTarget) tx) win)
      -- Basic canonical output scan checkpoints
      stInit = scanState forRejSub 0 canonicalOutput initCtrl outcomeScanning
      stReq = scanState forRejSub 0 canonicalOutput canonAfterReq outcomeScanning
      stVal = scanState forRejSub 0 canonicalOutput canonAfterVal outcomeScanning
      stTerm = scanState forRejSub 0 canonicalOutput canonTerminal outcomeCanonical
      -- Malformed output
      stMalInit = scanState accSub 0 malformedOutput initCtrl outcomeScanning
      stMalTerm = scanState accSub 0 malformedOutput initCtrl outcomeNonCanonical
      -- Empty 0-byte output
      stEmptyInit = scanState accSub 0 "" initCtrl outcomeScanning
      stEmptyTerm = scanState accSub 0 "" initCtrl outcomeNonCanonical
      -- Canonical output with inline datum
      dBytes = hex "d8799f0102ff"
      dOut = datumOutput dBytes
      -- Non-canonical 4-entry output with duplicate key 2 and no key 3 (Aiken defect)
      dupKey2Out = "\xa4" <> BS.drop 1 canonicalOutput <> "\x02" <> encItem dBytes <> "\x02" <> encItem dBytes
      dupAfterFirstKey2 = (datumBeforeFinish dBytes) {cEntries = 4}
      dupSecondOff = dupAfterFirstKey2.cCursor + 2
      dupAikenSecondKey2 =
        dupAfterFirstKey2
          { cStage = 5
          , cCursor = dupSecondOff
          , cOptCount = 2
          , cDatumOff = dupSecondOff
          , cDatumLen = toInteger (BS.length dBytes)
          , cPayRem = toInteger (BS.length dBytes)
          }
      stDupAtSecondKey2 = scanState forRejSub 0 dupKey2Out dupAfterFirstKey2 outcomeScanning
      stDupAikenLoop = scanState forRejSub 0 dupKey2Out dupAikenSecondKey2 outcomeScanning
      stDVal = scanState forRejSub 0 dOut datumAfterVal outcomeScanning
      stDKey2 = scanState forRejSub 0 dOut (datumAfterKey2 dBytes) outcomeScanning
      stDBeforeFinish = scanState forRejSub 0 dOut (datumBeforeFinish dBytes) outcomeScanning
      stDTermScan = scanState forRejSub 0 dOut (datumEnvelopeTerminal dBytes) outcomeCanonical
      stDOpened = datumScanState stDTermScan (datumOffsetOf dBytes) ""
      -- Multi-chunk datum output (> 4095 bytes: 4200-byte datum -> total 4245B, 2 chunks!)
      bigDatum = "\x9f" <> BS.replicate 4198 0x00 <> "\xff"
      bigOut = datumOutput bigDatum
      bigDOff = datumOffsetOf bigDatum
      bigDLen = toInteger (BS.length bigDatum)
      bigChunk0 = BS.take 4095 bigOut
      bigChunk1 = BS.drop 4095 bigOut
      bigAfterKey2 = datumAfterKey2 bigDatum
      bigAfterChunk0Payload =
        bigAfterKey2
          { cStage = 5
          , cCursor = 4095
          , cPayRem = bigDLen - (4095 - bigDOff)
          }
      bigAfterChunk1Payload =
        bigAfterKey2
          { cStage = 4
          , cCursor = bigDOff + bigDLen
          , cPayRem = 0
          }
      stBigVal = scanState forRejSub 0 bigOut datumAfterVal outcomeScanning
      stBigKey2 = scanState forRejSub 0 bigOut bigAfterKey2 outcomeScanning
      stBigMidPay = scanState forRejSub 0 bigOut bigAfterChunk0Payload outcomeScanning
      stBigEndPay = scanState forRejSub 0 bigOut bigAfterChunk1Payload outcomeScanning
      -- Multi-asset checkpoints: repeated policy, repeated asset, distinct ascending
      -- Header layout of multi-asset outputs: 0..32 (addr), 33..40 (01 82 1a 001e8480 a2/a1)
      -- a2 (2 policies): cursor = 41, valSize = 7 (82 1a 001e8480 a2)
      -- pol1 at 41..71 (58 1c <28B> a1/a2 = 31 bytes): cursor = 72, valSize = 38
      -- asset1 (41 01 01, 3B): cursor = 75, valSize = 41
      leafP1A1 = assetLeaf policy1 (hex "410101")
      leafP1A2 = assetLeaf policy1 (hex "410202")
      -- repeatedPolicyOutput: after closing policy 1 (1 asset: 41 01 01) -> stage 2 (policy_header) at cursor 75
      repPolAtPol2 =
        initCtrl
          { cStage = 2
          , cCursor = 75
          , cEntries = 2
          , cAddr = multiAssetAddr
          , cCoin = 2_000_000
          , cValSize = 41
          , cPolRem = 1
          , cPrevPol = policy1
          , cAssetCount = 1
          , cPeaks = [(0, leafP1A1)]
          }
      stRepPol = scanState accSub 0 repeatedPolicyOutput repPolAtPol2 outcomeScanning
      stRepPolFail = scanState accSub 0 repeatedPolicyOutput repPolAtPol2 outcomeNonCanonical
      -- repeatedAssetOutput: after reading first asset 41 01 01 -> stage 3 (asset) at cursor 75, asset_rem = 1
      repAssetAtA2 =
        initCtrl
          { cStage = 3
          , cCursor = 75
          , cEntries = 2
          , cAddr = multiAssetAddr
          , cCoin = 2_000_000
          , cValSize = 41
          , cPolRem = 1
          , cAssetRem = 1
          , cPolAssetCur = 1
          , cCurrPol = policy1
          , cPrevAsset = "\x01"
          , cAssetCount = 1
          , cPeaks = [(0, leafP1A1)]
          }
      stRepAsset = scanState accSub 0 repeatedAssetOutput repAssetAtA2 outcomeScanning
      stRepAssetFail = scanState accSub 0 repeatedAssetOutput repAssetAtA2 outcomeNonCanonical
      -- distinctAscendingOutput: reading 2nd asset of policy 1 (41 02 02) closes policy 1 -> stage 2 (policy_header) at cursor 78
      leafP2A1 = assetLeaf policy2 (hex "410201")
      distBeforeA2 = repAssetAtA2 {cPolRem = 2}
      distAfterA2 =
        initCtrl
          { cStage = 2
          , cCursor = 78
          , cEntries = 2
          , cAddr = multiAssetAddr
          , cCoin = 2_000_000
          , cValSize = 44
          , cPolRem = 1
          , cPrevPol = policy1
          , cAssetCount = 2
          , cPeaks = [(1, branchHash leafP1A1 leafP1A2)]
          }
      distAfterPol2 =
        distAfterA2
          { cStage = 3
          , cCursor = 109
          , cValSize = 75
          , cAssetRem = 1
          , cPolAssetCur = 0
          , cCurrPol = policy2
          }
      distAfterP2A1 =
        distAfterPol2
          { cStage = 4
          , cCursor = 112
          , cValSize = 78
          , cPolRem = 0
          , cAssetRem = 0
          , cPolAssetCur = 0
          , cPrevPol = policy2
          , cCurrPol = ""
          , cAssetCount = 3
          , cPeaks = [(0, leafP2A1), (1, branchHash leafP1A1 leafP1A2)]
          }
      stDistBeforeA2 = scanState forRejSub 0 distinctAscendingOutput distBeforeA2 outcomeScanning
      stDistAfterA2 = scanState forRejSub 0 distinctAscendingOutput distAfterA2 outcomeScanning
      stDistAfterPol2 = scanState forRejSub 0 distinctAscendingOutput distAfterPol2 outcomeScanning
      stDistAfterP2A1 = scanState forRejSub 0 distinctAscendingOutput distAfterP2A1 outcomeScanning
      -- Cardano value size cap boundary (5000 exact passes; 5001 fails)
      overCapOutput = BS.take 111 distinctAscendingOutput <> hex "1818"
      stCapAt5000In = scanState forRejSub 0 distinctAscendingOutput (distAfterPol2 {cValSize = 4997}) outcomeScanning
      stCapAt5000Out = scanState forRejSub 0 distinctAscendingOutput (distAfterP2A1 {cValSize = 5000}) outcomeScanning
      stCapAt5001In = scanState accSub 0 overCapOutput (distAfterPol2 {cValSize = 4997}) outcomeScanning
      stCapAt5001Out = scanState accSub 0 overCapOutput (distAfterPol2 {cValSize = 4997}) outcomeNonCanonical
      -- Continue skeleton uses a terminal transition (ownScript -> step04Hash, distinct scripts!)
      baseTermTx = mkTx stVal step04Hash stTerm
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseTermTx
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress step04Hash) tx)
             in mkRed i o canonicalOutput
          )
      badSubject = Constr 0 [I 2, I 0, I 0, B txBasic.tfTxId, B "", none]
      corruptedChunk1 = BS.cons 0xff (BS.drop 1 bigChunk1)
   in [ -- Accepting transitions across stages
        run "stage 0 (required_fields) -> stage 1 (self-loop)" Accept stInit ownScript stReq canonicalOutput
      , run "stage 1 (value_header) -> stage 4 (self-loop)" Accept stReq ownScript stVal canonicalOutput
      , run "stage 4 (finish_v1, no datum) -> step_04 canonical" Accept stVal step04Hash stTerm canonicalOutput
      , run "stage 4 (finish_v1) accepts empty window (window unread)" Accept stVal step04Hash stTerm ""
      , run "stage 0 malformed output -> step_04 non_canonical" Accept stMalInit step04Hash stMalTerm malformedOutput
      , run "empty 0-byte item -> step_04 non_canonical" Accept stEmptyInit step04Hash stEmptyTerm ""
      , run "stage 4 datum header -> stage 5 datum_payload (self-loop)" Accept stDVal ownScript stDKey2 dOut
      , run "stage 5 datum_payload (1-chunk) -> stage 4 (self-loop)" Accept stDKey2 ownScript stDBeforeFinish dOut
      , run "stage 4 (finish_v1, with datum) -> step_03_datum" Accept stDBeforeFinish step03DatumHash stDOpened dOut
      , run "multi-asset: distinct ascending 2nd asset closes policy 1 -> stage 2" Accept stDistBeforeA2 ownScript stDistAfterA2 distinctAscendingOutput
      , run "multi-asset: stage 2 policy 2 header -> stage 3" Accept stDistAfterA2 ownScript stDistAfterPol2 distinctAscendingOutput
      , run "multi-asset: stage 3 final asset closes policy 2 -> stage 4" Accept stDistAfterPol2 ownScript stDistAfterP2A1 distinctAscendingOutput
      , run "value cap: exact 5000-byte value succeeds -> stage 4" Accept stCapAt5000In ownScript stCapAt5000Out distinctAscendingOutput
      , run "value cap: 5001-byte value -> step_04 non_canonical" Accept stCapAt5001In step04Hash stCapAt5001Out overCapOutput
      , run "multi-asset: repeated policy_id -> step_04 non_canonical" Accept stRepPol step04Hash stRepPolFail repeatedPolicyOutput
      , run "multi-asset: repeated asset_name -> step_04 non_canonical" Accept stRepAsset step04Hash stRepAssetFail repeatedAssetOutput
      , run
          "4-entry duplicate key 2 self-loop (Aiken false-slash defect)"
          (AikenDefect "ledger_output_scan_v1 accepts duplicate key 2 in a 4-entry output map")
          stDupAtSecondKey2
          ownScript
          stDupAikenLoop
          dupKey2Out
      , -- Multi-chunk window rules (token stage vs payload stage)
        run "multi-chunk token stage (stage 4): 2-chunk window -> stage 5" Accept stBigVal ownScript stBigKey2 bigOut
      , run "multi-chunk payload stage (stage 5): 1-chunk window (chunk 0) -> cursor 4095" Accept stBigKey2 ownScript stBigMidPay bigChunk0
      , run "multi-chunk payload stage (stage 5): 1-chunk window (chunk 1) -> stage 4" Accept stBigMidPay ownScript stBigEndPay bigChunk1
      , run "multi-chunk token stage (stage 4) given 1-chunk window refused" Reject stBigVal ownScript stBigKey2 bigChunk0
      , run "multi-chunk token stage (stage 4) corrupted 2nd chunk refused" Reject stBigVal ownScript stBigKey2 (bigChunk0 <> corruptedChunk1)
      , run "multi-chunk payload stage (stage 5) given 2-chunk window refused" Reject stBigKey2 ownScript stBigMidPay bigOut
      , -- Routing & checkpoint guards
        run "scanning transition routed to step_04 refused" Reject stInit step04Hash stReq canonicalOutput
      , run "terminal canonical (no datum) routed to ownScript refused" Reject stVal ownScript stTerm canonicalOutput
      , run "terminal canonical with datum skipping step_03_datum -> step_04 refused" Reject stDBeforeFinish step04Hash stDTermScan dOut
      , run "datum step opened with cursor + 1 refused" Reject stDBeforeFinish step03DatumHash (datumScanState stDTermScan (datumOffsetOf dBytes + 1) "") dOut
      , run "terminal non-canonical routed to ownScript refused" Reject stMalInit ownScript stMalTerm malformedOutput
      , run "substituted window (wrong chunk hash) refused" Reject stInit ownScript stReq malformedOutput
      , run "short window refused" Reject stInit ownScript stReq (BS.take 20 canonicalOutput)
      , run "oversized window (+1 byte) refused" Reject stInit ownScript stReq (canonicalOutput <> "\x00")
      , run "replayed checkpoint (next_state == state) refused" Reject stInit ownScript stInit canonicalOutput
      , run "forged next_state outcome while scanning refused" Reject stInit step04Hash (scanState forRejSub 0 canonicalOutput canonAfterReq outcomeCanonical) canonicalOutput
      , -- Input state well-formedness guards
        run "input outcome == canonical (1) refused" Reject stTerm step04Hash stTerm canonicalOutput
      , run "input outcome == non_canonical (2) refused" Reject stMalTerm step04Hash stMalTerm malformedOutput
      , run "input outcome == absent (3) refused" Reject (absentState forRejSub 0) step04Hash (absentState forRejSub 0) ""
      , run "forged input item_length (+1) refused" Reject (rawScanState forRejSub 0 (toInteger (BS.length canonicalOutput) + 1) (blake canonicalOutput) (chunkHashesOf canonicalOutput) initCtrl outcomeScanning) ownScript stReq canonicalOutput
      , run "forged input item_length > 16384 refused" Reject (rawScanState forRejSub 0 (maxOutputBytes + 1) (blake canonicalOutput) (replicate 5 (bytes 32 0xaa)) initCtrl outcomeScanning) ownScript stReq canonicalOutput
      , run "forged input output_index == -1 refused" Reject (scanState forRejSub (-1) canonicalOutput initCtrl outcomeScanning) ownScript (scanState forRejSub (-1) canonicalOutput canonAfterReq outcomeScanning) canonicalOutput
      , run "forged input item_hash 31 bytes refused" Reject (rawScanState forRejSub 0 (toInteger (BS.length canonicalOutput)) (bytes 31 0xaa) (chunkHashesOf canonicalOutput) initCtrl outcomeScanning) ownScript stReq canonicalOutput
      , run "forged input chunk_hashes wrong count refused" Reject (rawScanState forRejSub 0 (toInteger (BS.length canonicalOutput)) (blake canonicalOutput) (chunkHashesOf canonicalOutput <> [bytes 32 0xbb]) initCtrl outcomeScanning) ownScript stReq canonicalOutput
      , run "forged input chunk_hash 31 bytes refused" Reject (rawScanState forRejSub 0 (toInteger (BS.length canonicalOutput)) (blake canonicalOutput) [bytes 31 0xaa] initCtrl outcomeScanning) ownScript stReq canonicalOutput
      , run "forged input non-canonical subject refused" Reject (scanState badSubject 0 canonicalOutput initCtrl outcomeScanning) ownScript (scanState badSubject 0 canonicalOutput canonAfterReq outcomeScanning) canonicalOutput
      , run "forged input control version 2 refused" Reject (scanState forRejSub 0 canonicalOutput (initCtrl {cVersion = 2}) outcomeScanning) ownScript stReq canonicalOutput
      , -- ShapeOnly cases
        spend
          params
          "Args with fourth field"
          (ShapeOnly "input_index, output_index and window are read and checked as before; the trailing field is unread and reaches no output")
          baseTermTx
          (Constr 1 [Constr 0 [I 0, I 0, B canonicalOutput, I 9]])
      , spend
          params
          "Args under constructor 1"
          (ShapeOnly "Args is a one-constructor record with no arm to select; all three fields are read and checked as before")
          baseTermTx
          (Constr 1 [Constr 1 [I 0, I 0, B canonicalOutput]])
      , spend
          params
          "finish step with non-bytes window"
          (ShapeOnly "finish_v1 at stage 4 with cursor == item_length reads no byte of window and writes no window byte to any output")
          baseTermTx
          (Constr 1 [Constr 0 [I 0, I 0, I 0]])
      ]
        <> cancelCases step3Params name (some stInit)
        <> continueSkeleton

-- Step 03 datum cases ---------------------------------------------------------

step3DatumParams :: CurrencySymbol -> [Data]
step3DatumParams thread = [B step04Hash, B (symbolBytes thread)]

step03DatumCases :: [Case]
step03DatumCases =
  let name = BS.pack cat4 <> hash28 0x5c
      params = step3DatumParams threadCs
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
      -- Simple canonical datum: 9f 01 02 ff (4 bytes)
      dCanon = hex "9f0102ff"
      outCanon = datumOutput dCanon
      offCanon = datumOffsetOf dCanon
      scanCanon = scanState forRejSub 0 outCanon (datumEnvelopeTerminal dCanon) outcomeCanonical
      scanCanonNon = scanState forRejSub 0 outCanon (datumEnvelopeTerminal dCanon) outcomeNonCanonical
      openedCanon = datumScanState scanCanon offCanon ""
      listRoot0 = stackRoot [listFrame False] ""
      paused1Canon = datumScanState scanCanon (offCanon + 1) listRoot0
      -- Nested list datum: 9f 9f 00 ff ff (to exercise non-empty tail_root!)
      dNested = hex "9f9f00ffff"
      outNested = datumOutput dNested
      offNested = datumOffsetOf dNested
      scanNested = scanState forRejSub 0 outNested (datumEnvelopeTerminal dNested) outcomeCanonical
      tailOuter = stackRoot [listFrame True] ""
      -- After reading 9f (outer), 9f (inner -> outer becomes started=True, inner started=False), 00 (inner becomes started=True):
      -- cursor at first ff (offNested + 3); stack top = ListFrame(True), hidden tail = [ListFrame(True)]
      midNested = datumScanState scanNested (offNested + 3) (stackRoot [listFrame True] tailOuter)
      -- Reading 1 node (first ff) closes inner list -> revealed = [], pauses because tailOuter /= ""
      afterCloseInner = datumScanState scanNested (offNested + 4) tailOuter
      -- Non-canonical datum: 9f 01 ff 00 (trailing byte)
      dBad = hex "9f01ff00"
      outBad = datumOutput dBad
      offBad = datumOffsetOf dBad
      scanBad = scanState accSub 0 outBad (datumEnvelopeTerminal dBad) outcomeCanonical
      scanBadNon = scanState accSub 0 outBad (datumEnvelopeTerminal dBad) outcomeNonCanonical
      openedBad = datumScanState scanBad offBad ""
      -- Multi-chunk datum (> 4095B, spans chunk 0 and chunk 1): 9f (00 * 4198) ff -> 4200B, total output = 4245B
      bigDatum = "\x9f" <> BS.replicate 4198 0x00 <> "\xff"
      bigOut = datumOutput bigDatum
      bigOff = datumOffsetOf bigDatum
      bigScan = scanState forRejSub 0 bigOut (datumEnvelopeTerminal bigDatum) outcomeCanonical
      bigOpened = datumScanState bigScan bigOff ""
      bigPaused1 = datumScanState bigScan (bigOff + 1) listRoot0
      -- 3-chunk datum (> 8190B, so full = False on the first 2-chunk window!)
      hugeDatum = "\x9f" <> BS.replicate 9000 0x00 <> "\xff"
      hugeOut = datumOutput hugeDatum
      hugeOff = datumOffsetOf hugeDatum
      hugeScan = scanState forRejSub 0 hugeOut (datumEnvelopeTerminal hugeDatum) outcomeCanonical
      hugeOpened = datumScanState hugeScan hugeOff ""
      hugeWin01 = BS.take 8190 hugeOut
      hugePaused1 = datumScanState hugeScan (hugeOff + 1) listRoot0
      -- Exact chunk-boundary terminal datum: item_length == 2 * 4095 == 8190, cursor == 8190 closing MapFrame(0)
      -- Envelope overhead for 3-byte bytes head (59 NN NN): 41 + 1 (02) + 3 (59 NN NN) = 45 bytes
      -- Datum length = 8190 - 45 = 8145 bytes: a1 00 9f (00 * 8141) ff
      exactEndDatum = "\xa1\x00\x9f" <> BS.replicate 8141 0x00 <> "\xff"
      exactEndOut = datumOutput exactEndDatum -- length == 8190
      exactEndScan = scanState forRejSub 0 exactEndOut (datumEnvelopeTerminal exactEndDatum) outcomeCanonical
      exactEndChunk1 = BS.drop 4095 exactEndOut
      -- At cursor == 8190 (past last byte), MapFrame { remaining = 0 } still on stack!
      exactEndAtEnd = datumScanState exactEndScan 8190 (stackRoot [mapFrame 0] "")
      -- Continue skeleton uses a finishing tx (ownScript -> step04Hash)
      baseFinishTx = mkTx openedCanon step04Hash scanCanon
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseFinishTx
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress step04Hash) tx)
             in mkRed i o outCanon [] "" 10
          )
      corruptedBigChunk1 = BS.take 4095 bigOut <> BS.cons 0xff (BS.drop 4096 bigOut)
   in [ -- Accepting paths
        run "canonical datum finished in one call -> step_04" Accept openedCanon step04Hash scanCanon outCanon [] "" 10
      , run "non-canonical datum -> step_04 with outcome_non_canonical" Accept openedBad step04Hash scanBadNon outBad [] "" 10
      , run "paused read (budget 1) -> self-loop with stack_root" Accept openedCanon ownScript paused1Canon outCanon [] "" 1
      , run "resumed read from stored stack_root -> step_04 canonical" Accept paused1Canon step04Hash scanCanon outCanon [listFrame False] "" 10
      , run "resumed read with non-empty tail_root pauses when revealed closes" Accept midNested ownScript afterCloseInner outNested [listFrame True] tailOuter 10
      , run "multi-chunk datum (2 chunks, full=True): paused read" Accept bigOpened ownScript bigPaused1 bigOut [] "" 1
      , run "multi-chunk datum (3 chunks, full=False): 2-chunk window pause" Accept hugeOpened ownScript hugePaused1 hugeWin01 [] "" 1
      , run "exact chunk-boundary terminal (cursor == item_length == 8190) closes MapFrame(0)" Accept exactEndAtEnd step04Hash exactEndScan exactEndChunk1 [mapFrame 0] "" 10
      , -- Zero-budget pause matches Aiken (PORT-STATE observation)
        run "zero-budget pause (node_budget == 0) stores identical state" Accept openedCanon ownScript openedCanon outCanon [] "" 0
      , -- Mandatory stack_root authentication rejections (PORT-STATE line 832)
        run "forged well-typed frames not hashing to stack_root refused" Reject paused1Canon step04Hash scanCanon outCanon [listFrame True] "" 10
      , run "hidden stack claimed empty (revealed=[], tail_root='') refused" Reject paused1Canon step04Hash scanCanon outCanon [] "" 10
      , run "mismatched tail_root with matching revealed refused" Reject midNested ownScript afterCloseInner outNested [listFrame True] (bytes 32 0xee) 10
      , -- Routing, outcome & window guards
        run "paused read routed to step_04 refused" Reject openedCanon step04Hash scanCanon outCanon [] "" 1
      , run "finished canonical read routed to ownScript refused" Reject openedCanon ownScript scanCanon outCanon [] "" 10
      , run "non-canonical datum claimed canonical refused" Reject openedBad step04Hash scanBad outBad [] "" 10
      , run "canonical datum claimed non-canonical refused" Reject openedCanon step04Hash scanCanonNon outCanon [] "" 10
      , run "substituted window refused" Reject openedCanon step04Hash scanCanon (datumOutput (hex "9f0103ff")) [] "" 10
      , run "oversized window (+1 byte) refused" Reject openedCanon step04Hash scanCanon (outCanon <> "\x00") [] "" 10
      , run "multi-chunk datum missing 2nd chunk refused" Reject bigOpened ownScript bigPaused1 (BS.take 4095 bigOut) [] "" 1
      , run "multi-chunk datum corrupted 2nd chunk refused" Reject bigOpened ownScript bigPaused1 corruptedBigChunk1 [] "" 1
      , -- ShapeOnly cases
        spend
          params
          "Args with seventh field"
          (ShapeOnly "all six step-03-datum fields are read and checked as before; the trailing field is unread and reaches no output")
          baseFinishTx
          (Constr 1 [Constr 0 [I 0, I 0, B outCanon, List [], B "", I 10, I 9]])
      , spend
          params
          "Args under constructor 1"
          (ShapeOnly "Args is a one-constructor record with no arm to select; all six fields are read and checked as before")
          baseFinishTx
          (Constr 1 [Constr 1 [I 0, I 0, B outCanon, List [], B "", I 10]])
      ]
        <> cancelCases step3DatumParams name (some openedCanon)
        <> continueSkeleton

-- Step 04 cases ---------------------------------------------------------------

step4Params :: Roles -> [Data]
step4Params r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy)]

step04Cases :: [Case]
step04Cases =
  let name = BS.pack cat4 <> hash28 0x5d
      bigDatum = "\x9f" <> BS.replicate 4198 0x00 <> "\xff"
      bigOut = datumOutput bigDatum
      badSubject = Constr 0 [I 2, I 0, I 0, B txBasic.tfTxId, B "", none]
      badDirSubject = Constr 0 [I 1, I 1, I 0, B txBasic.tfTxId, B "", none]
      closing =
        Closing
          { parameters = step4Params
          , threadName = name
          , established =
              [ ("accepted + non_canonical convicts", scanState accSub 0 malformedOutput initCtrl outcomeNonCanonical)
              , ("forced valid + non_canonical convicts", scanState forValidSub 0 malformedOutput initCtrl outcomeNonCanonical)
              , ("forced rejection + canonical exact terminal convicts", scanState forRejSub 0 canonicalOutput canonTerminal outcomeCanonical)
              , ("forced rejection + multi-chunk canonical exact terminal convicts", scanState forRejSub 0 bigOut (datumEnvelopeTerminal bigDatum) outcomeCanonical)
              , ("forced rejection + absent out-of-range convicts", absentState (forRejAt 2) 2)
              , ("forced rejection + absent negative index -1 convicts", absentState (forRejAt (-1)) (-1))
              , ("compound: non_canonical output 0 convicts OutputNonCanonical 1", scanState (forRejAt 1) 0 malformedOutput initCtrl outcomeNonCanonical)
              , ("compound: non_canonical output 0 convicts OutputRefScriptMalformed 0", scanState (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 26 [I 0]))) 0 malformedOutput initCtrl outcomeNonCanonical)
              , ("compound: non_canonical output 0 convicts PlutusScriptUndecodable (1,0,1)", scanState (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 48 [I 1, I 0, I 1]))) 0 malformedOutput initCtrl outcomeNonCanonical)
              , ("compound: non_canonical output 0 convicts output NetworkIdMismatch", scanState (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 5 []))) 0 malformedOutput initCtrl outcomeNonCanonical)
              , ("compound: non_canonical output 1 convicts Purpose MissingRedeemer", scanState (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 32 [I 0, I 0]))) 1 malformedOutput initCtrl outcomeNonCanonical)
              , ("compound: non_canonical output 1 convicts Phase 12 ValueNotPreserved", scanState (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 46 []))) 1 malformedOutput initCtrl outcomeNonCanonical)
              ]
          , refused =
              [ ("honest accepted + canonical refused", scanState accSub 0 canonicalOutput canonTerminal outcomeCanonical)
              , ("honest forced valid + canonical refused", scanState forValidSub 0 canonicalOutput canonTerminal outcomeCanonical)
              , ("honest forced rejection + non_canonical refused", scanState forRejSub 0 malformedOutput initCtrl outcomeNonCanonical)
              , ("compound: absent output cannot convict Phase 12", absentState (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 46 []))) 2)
              , ("compound: canonical output cannot convict Phase 12", scanState (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 46 []))) 0 canonicalOutput canonTerminal outcomeCanonical)
              , ("compound: non_canonical output 1 cannot convict OutputNonCanonical 0", scanState (forRejAt 0) 1 malformedOutput initCtrl outcomeNonCanonical)
              , ("compound: non_canonical output 1 cannot convict output NetworkIdMismatch", scanState (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 5 []))) 1 malformedOutput initCtrl outcomeNonCanonical)
              , ("compound: non_canonical output 0 cannot convict RedeemerItemNonCanonical", scanState (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 24 [I 0]))) 0 malformedOutput initCtrl outcomeNonCanonical)
              , ("compound: non_canonical output 0 cannot convict Phase 7 InputAbsent", scanState (forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 18 [I 0, I 0]))) 0 malformedOutput initCtrl outcomeNonCanonical)
              , ("accepted + absent refused", absentState accSub 2)
              , ("forced rejection + scanning (0) refused", scanState forRejSub 0 canonicalOutput initCtrl outcomeScanning)
              , ("accepted + scanning (0) refused", scanState accSub 0 malformedOutput initCtrl outcomeScanning)
              , ("invalid outcome 4 refused", scanState accSub 0 malformedOutput initCtrl 4)
              , ("invalid outcome -1 refused", scanState accSub 0 malformedOutput initCtrl (-1))
              , ("canonical outcome with non-terminal stage 4 refused", scanState forRejSub 0 canonicalOutput canonAfterVal outcomeCanonical)
              , ("canonical outcome with short cursor refused", scanState forRejSub 0 canonicalOutput (canonTerminal {cCursor = 40}) outcomeCanonical)
              , ("non_canonical with negative output_index -1 refused", scanState accSub (-1) malformedOutput initCtrl outcomeNonCanonical)
              , ("non_canonical with item_length > 16384 refused", rawScanState accSub 0 (maxOutputBytes + 1) (blake malformedOutput) (replicate 5 (bytes 32 0xaa)) initCtrl outcomeNonCanonical)
              , ("non_canonical with 31-byte item_hash refused", rawScanState accSub 0 (toInteger (BS.length malformedOutput)) (bytes 31 0xaa) (chunkHashesOf malformedOutput) initCtrl outcomeNonCanonical)
              , ("non_canonical with wrong chunk_hashes count refused", rawScanState accSub 0 (toInteger (BS.length malformedOutput)) (blake malformedOutput) [] initCtrl outcomeNonCanonical)
              , ("non_canonical with 31-byte chunk hash refused", rawScanState accSub 0 (toInteger (BS.length malformedOutput)) (blake malformedOutput) [bytes 31 0xaa] initCtrl outcomeNonCanonical)
              , ("non_canonical with malformed control version 2 refused", scanState accSub 0 malformedOutput (initCtrl {cVersion = 2}) outcomeNonCanonical)
              , ("non_canonical with non-canonical subject refused", scanState badSubject 0 malformedOutput initCtrl outcomeNonCanonical)
              , ("absent with non-canonical subject refused", absentState badDirSubject 2)
              ]
          }
   in finalizeCases closing
        <> cancelCases (\t -> step4Params roles {threadPolicy = t}) name (some (scanState accSub 0 malformedOutput initCtrl outcomeNonCanonical))

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "transaction_output_non_canonical"
    [ differentialPort ledger "fraud_proofs/transaction_output_non_canonical/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/transaction_output_non_canonical/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/transaction_output_non_canonical/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/transaction_output_non_canonical/step_02.main.else" (purposeCases (step2Params threadCs))
    , differentialPort ledger "fraud_proofs/transaction_output_non_canonical/step_03.main.spend" step03Cases
    , testCase "step_03 routes 4-entry duplicate key 2 to step_04 non_canonical (port accepts, Aiken rejects)" $ do
        let title = "fraud_proofs/transaction_output_non_canonical/step_03.main.spend"
            dBytes = hex "d8799f0102ff"
            dupKey2Out = "\xa4" <> BS.drop 1 canonicalOutput <> "\x02" <> encItem dBytes <> "\x02" <> encItem dBytes
            dupAfterFirstKey2 = (datumBeforeFinish dBytes) {cEntries = 4}
            stIn = scanState forRejSub 0 dupKey2Out dupAfterFirstKey2 outcomeScanning
            stOut = scanState forRejSub 0 dupKey2Out dupAfterFirstKey2 outcomeNonCanonical
            name = BS.pack cat4 <> hash28 0x5b
            params = step3Params threadCs
            tx =
              emptyTx
                { inputs = [threadIn name (stepDatum (some stIn))]
                , outputs = [nextOut step04Hash name (stepDatum (some stOut))]
                , signatories = [prover]
                }
            red = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr (scriptAddress step04Hash) tx), B dupKey2Out]]
            c = spend params "dupKey2" Accept tx red
            ctx = toData c.scriptContext
            ported = case lookup title (scripts preprodTesting) of
              Just s -> s
              Nothing -> error "missing step_03 script"
            args = params <> [ctx]
        case evaluated ported args of
          (Just (PLC.Some (PLC.ValueOf PLC.DefaultUniUnit ())), _) -> pure ()
          (other, _) -> assertBool ("port expected Accept, got " <> show other) False
    , differentialPort ledger "fraud_proofs/transaction_output_non_canonical/step_03.main.else" (purposeCases (step3Params threadCs))
    , differentialPort ledger "fraud_proofs/transaction_output_non_canonical/step_03_datum.main.spend" step03DatumCases
    , differentialPort ledger "fraud_proofs/transaction_output_non_canonical/step_03_datum.main.else" (purposeCases (step3DatumParams threadCs))
    , differentialPort ledger "fraud_proofs/transaction_output_non_canonical/step_04.main.spend" step04Cases
    , differentialPort ledger "fraud_proofs/transaction_output_non_canonical/step_04.main.else" (purposeCases (step4Params roles))
    ]
