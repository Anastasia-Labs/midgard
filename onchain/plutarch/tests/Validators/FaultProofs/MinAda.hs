{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @min_ada@ (P063: @step_01@, @step_02@,
@step_02_yields.tx@, and @step_03@; @step_04@ is in
@Validators.FaultProofs.Finalizers@) against the Aiken build.
-}
module Validators.FaultProofs.MinAda (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  arrayHeader,
  blake,
  encItem,
  fieldOf,
  grammarCheckpoint,
  grammarDigest,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.MinAda (
  minAdaOutputOverheadBytes,
  minAdaTxYieldRole,
  outputBelowMinAdaReasonTag,
 )
import Midgard.FaultProof.TransactionOutputNonCanonical (
  outcomeCanonical,
  outcomeScanning,
  scanChunkBytes,
 )
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  bytes,
  cancelCases,
  continueCases,
  inline,
  none,
  ownRef,
  purposeCases,
  refAt,
  some,
  stepDatum,
  wallet,
  walletIn,
 )
import Validators.FaultProofs.SubjectFixture

-- Protocol identity & compiled scripts ----------------------------------------

-- | Protocol category id for @minAda@ (@0000001f@).
cat4 :: [Word8]
cat4 = [0, 0, 0, 0x1f]

step03Hash, step04Hash, authPolicy, yieldScriptHash, otherScript :: ByteString
step03Hash = scanHash
step04Hash = terminalHash
authPolicy = hash28 0x35
yieldScriptHash = hash28 0xab
otherScript = hash28 0x5d

yieldRef :: TxOutRef
yieldRef = refAt 0x48 0

secondThreadRef :: TxOutRef
secondThreadRef = refAt 0x44 2

minAdaReason :: Integer -> Data
minAdaReason idx = Constr outputBelowMinAdaReasonTag [I idx]

wrongReason :: Data
wrongReason = Constr 6 [] -- FeeBelowMinimum

-- Output, control & state constructors ----------------------------------------

canonicalOutput :: ByteString
canonicalOutput =
  hex "a200581d601111111111111111111111111111111111111111111111111111111101821a004c4b40a0"

malformedOutput :: ByteString
malformedOutput =
  hex "b80200581d6011111111111111111111111111111111111111111111111111111101821a004c4b40a0"

canonicalAddr, multiAssetAddr :: ByteString
canonicalAddr = hex "6011111111111111111111111111111111111111111111111111111111"
multiAssetAddr = hex "6047474747474747474747474747474747474747474747474747474747"

datumOutput :: ByteString -> ByteString
datumOutput datumBytes =
  "\xa3" <> BS.drop 1 canonicalOutput <> "\x02" <> encItem datumBytes

datumOffsetOf :: ByteString -> Integer
datumOffsetOf datumBytes =
  let itemLen = BS.length datumBytes
      headLen
        | itemLen < 24 = 1
        | itemLen < 256 = 2
        | otherwise = 3
   in 42 + headLen

distinctAscendingOutput, repeatedAssetOutput :: ByteString
distinctAscendingOutput =
  hex "a200581d604747474747474747474747474747474747474747474747474747474701821a001e8480a2581c11111111111111111111111111111111111111111111111111110001a2410101410202581c11111111111111111111111111111111111111111111111111110002a1410201"
repeatedAssetOutput =
  hex "a200581d604747474747474747474747474747474747474747474747474747474701821a001e8480a1581c11111111111111111111111111111111111111111111111111110001a2410101410102"

policy1 :: ByteString
policy1 = hex "11111111111111111111111111111111111111111111111111110001"

assetLeaf :: ByteString -> ByteString -> ByteString
assetLeaf pol rawNameQty = blake ("MidgardLedgerOutputAssetLeafV1\x83\x58\x1c" <> pol <> rawNameQty)

chunkHashesOf :: ByteString -> [ByteString]
chunkHashesOf bs = go 0
  where
    total = BS.length bs
    c = fromInteger scanChunkBytes
    go off
      | off >= total = []
      | otherwise = blake (BS.take c (BS.drop off bs)) : go (off + c)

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

neutralSubject :: ByteString -> Data
neutralSubject tid = Constr 0 [I 1, I 0, I 0, B tid, B "", none]

scanState :: ByteString -> Integer -> ByteString -> Ctrl -> Integer -> Data
scanState tid idx item ctrl outcome =
  Constr
    0
    [ neutralSubject tid
    , I idx
    , I (toInteger (BS.length item))
    , B (blake item)
    , List (B <$> chunkHashesOf item)
    , ctrlData ctrl
    , I outcome
    ]

step02State :: ByteString -> Bool -> ByteString -> Integer -> Integer -> ByteString -> Integer -> Data
step02State gHash gDone wHash dir kind tid outIdx =
  Constr 0 [B gHash, boolD gDone, B wHash, I dir, I kind, B tid, Constr 0 [I outIdx]]

step03Scan :: Integer -> Data -> Data
step03Scan dir scan = Constr 0 [I dir, scan]

step03Descriptor :: Integer -> Integer -> Integer -> Data
step03Descriptor dir totalLen lovelace = Constr 1 [I dir, I totalLen, I lovelace]

step03Absent :: Integer -> Data
step03Absent dir = Constr 2 [I dir]

predicateAuthenticated :: Data
predicateAuthenticated = Constr 0 []

minAdaFloor :: Integer -> Integer
minAdaFloor totalLen = preprodTesting.coinsPerUtxoByte * (minAdaOutputOverheadBytes + totalLen)

-- Shared transaction fixtures -------------------------------------------------

txOne :: TxFixture
txOne = mkTxFixture baseBody {bOutputs = [canonicalOutput]}

txInvalid :: TxFixture
txInvalid = mkTxFixture baseBody {bOutputs = [canonicalOutput], bValidityCode = 1}

-- 35 outputs to exercise multi-batch (32 + 3) grammar certification & walk skip
outputs35 :: [ByteString]
outputs35 = replicate 34 canonicalOutput <> [datumOutput (hex "d8799f0102ff")]

txMany :: TxFixture
txMany = mkTxFixture baseBody {bOutputs = outputs35}

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x7e

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x74), I 17]

-- Step 01 cases ---------------------------------------------------------------

step01Cases :: [Case]
step01Cases =
  let hdrAcc = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      mkSt dir kind tid idx = step02State "" False "" dir kind tid idx
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdrAcc txOne txPhasRoot none (mkSt 0 0 txOne.tfTxId 0)
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdrAcc txOne txPhasRoot none (mkSt 0 0 txOne.tfTxId 0)
      (txInv, inclInv) = acceptedBlockTx cat4 hdrAcc txInvalid txPhasRoot none (mkSt 0 0 txInvalid.tfTxId 0)
      (txNegAcc, inclNegAcc) = acceptedBlockTx cat4 hdrAcc txOne txPhasRoot none (mkSt 0 0 txOne.tfTxId (-1))
      (txPrior, inclPrior) = acceptedBlockTx cat4 hdrAcc txOne txPhasRoot (some (I 0)) (mkSt 0 0 txOne.tfTxId 0)
      (txWrongIdx, _) = acceptedBlockTx cat4 hdrAcc txOne txPhasRoot none (mkSt 0 0 txOne.tfTxId 1)
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txOne Nothing)
      (fRootR0, fMemR0) = forcedMembership forcedKey (forcedLeaf txOne (Just (minAdaReason 0)))
      (fRootRNeg, fMemRNeg) = forcedMembership forcedKey (forcedLeaf txOne (Just (minAdaReason (-1))))
      hugeIdx = 9_223_372_036_854_775_808
      (fRootRHuge, fMemRHuge) = forcedMembership forcedKey (forcedLeaf txOne (Just (minAdaReason hugeIdx)))
      (fRootWR, fMemWR) = forcedMembership forcedKey (forcedLeaf txOne (Just wrongReason))
      (fRootLaterMinAda, fMemLaterMinAda) = forcedMembership forcedKey (forcedLeaf txOne (Just (minAdaReason 1)))
      (fRootOutAsset, fMemOutAsset) = forcedMembership forcedKey (forcedLeaf txOne (Just (Constr 43 [I 0, I 0])))
      (fRootMintAsset, fMemMintAsset) = forcedMembership forcedKey (forcedLeaf txOne (Just (Constr 44 [I 0])))
      (fRootValNotPres, fMemValNotPres) = forcedMembership forcedKey (forcedLeaf txOne (Just (Constr 46 [])))
      (fRootInAsset, fMemInAsset) = forcedMembership forcedKey (forcedLeaf txOne (Just (Constr 42 [I 0, I 0])))
      hdrFV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      hdrFR0 = headerDataFor emptyRoot 0 fRootR0 1 10 44 155_381
      hdrFRNeg = headerDataFor emptyRoot 0 fRootRNeg 1 10 44 155_381
      hdrFRHuge = headerDataFor emptyRoot 0 fRootRHuge 1 10 44 155_381
      hdrFWR = headerDataFor emptyRoot 0 fRootWR 1 10 44 155_381
      hdrFLaterMinAda = headerDataFor emptyRoot 0 fRootLaterMinAda 1 10 44 155_381
      hdrFOutAsset = headerDataFor emptyRoot 0 fRootOutAsset 1 10 44 155_381
      hdrFMintAsset = headerDataFor emptyRoot 0 fRootMintAsset 1 10 44 155_381
      hdrFValNotPres = headerDataFor emptyRoot 0 fRootValNotPres 1 10 44 155_381
      hdrFInAsset = headerDataFor emptyRoot 0 fRootInAsset 1 10 44 155_381
      mkForcedSrc tx hdr mem = Constr 0 [I (inputAt tx), I (outputAtAddr (scriptAddress nextHash) tx), hdr, mem]
      (txFV, _) = forcedContinueTx cat4 hdrFV fMemV none (mkSt 0 1 txOne.tfTxId 0)
      (txFVNeg, _) = forcedContinueTx cat4 hdrFV fMemV none (mkSt 0 1 txOne.tfTxId (-1))
      (txFVWrongDir, _) = forcedContinueTx cat4 hdrFV fMemV none (mkSt 1 1 txOne.tfTxId 0)
      (txFVPrior, _) = forcedContinueTx cat4 hdrFV fMemV (some (I 0)) (mkSt 0 1 txOne.tfTxId 0)
      (txFR0, _) = forcedContinueTx cat4 hdrFR0 fMemR0 none (mkSt 1 1 txOne.tfTxId 0)
      (txFR0WrongDir, _) = forcedContinueTx cat4 hdrFR0 fMemR0 none (mkSt 0 1 txOne.tfTxId 0)
      (txFR0WrongIdx, _) = forcedContinueTx cat4 hdrFR0 fMemR0 none (mkSt 1 1 txOne.tfTxId 1)
      (txFRNeg, _) = forcedContinueTx cat4 hdrFRNeg fMemRNeg none (mkSt 1 1 txOne.tfTxId (-1))
      (txFRNegBad, _) = forcedContinueTx cat4 hdrFRNeg fMemRNeg none (mkSt 1 1 txOne.tfTxId (-2))
      (txFRHuge, _) = forcedContinueTx cat4 hdrFRHuge fMemRHuge none (mkSt 1 1 txOne.tfTxId hugeIdx)
      (txFWR, _) = forcedContinueTx cat4 hdrFWR fMemWR none (mkSt 1 1 txOne.tfTxId 0)
      (txFCompLaterMinAda, _) = forcedContinueTx cat4 hdrFLaterMinAda fMemLaterMinAda none (mkSt 0 1 txOne.tfTxId 0)
      (txFCompOutAsset, _) = forcedContinueTx cat4 hdrFOutAsset fMemOutAsset none (mkSt 0 1 txOne.tfTxId 0)
      (txFCompOutAssetEarlier, _) = forcedContinueTx cat4 hdrFOutAsset fMemOutAsset none (mkSt 0 1 txOne.tfTxId 1)
      (txFCompMintAsset, _) = forcedContinueTx cat4 hdrFMintAsset fMemMintAsset none (mkSt 0 1 txOne.tfTxId 0)
      (txFCompValNotPres, _) = forcedContinueTx cat4 hdrFValNotPres fMemValNotPres none (mkSt 0 1 txOne.tfTxId 0)
      (txFCompValNotPresNeg, _) = forcedContinueTx cat4 hdrFValNotPres fMemValNotPres none (mkSt 0 1 txOne.tfTxId (-1))
      (txFCompInAsset, _) = forcedContinueTx cat4 hdrFInAsset fMemInAsset none (mkSt 0 1 txOne.tfTxId 0)
      contRed fOpt tOpt idx = Constr 1 [Constr 0 [fOpt, tOpt, Constr 0 [I idx]]]
      nameAcc = threadNameFor cat4 hdrAcc
      params = step1Params threadCs
      -- Helper for continueCases on AcceptedSource route
      accEditRed edit tx =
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
                    , B txOne.tfTxId
                    , B txOne.tfNormalSource
                    , B txPhasRoot
                    , List []
                    ]
                ]
         in contRed none (some incl) 0
      continueSkeleton = continueCases "continue" params threadCs nameAcc txDirect accEditRed
   in [ spend params "AcceptedSource: direct phas output_index 0" Accept txDirect (contRed none (some inclDirect) 0)
      , spend params "AcceptedSource: published-chunk output_index 0" Accept txChunk (contRed none (some inclChunk) 0)
      , spend params "AcceptedSource: invalid tx (validity_code=1) refused" Reject txInv (contRed none (some inclInv) 0)
      , spend params "AcceptedSource: negative output_index -1 refused" Reject txNegAcc (contRed none (some inclNegAcc) (-1))
      , spend params "AcceptedSource: non-empty prior state refused" Reject txPrior (contRed none (some inclPrior) 0)
      , spend params "AcceptedSource: neither forced_source nor tx_inclusion refused" Reject txDirect (contRed none none 0)
      , spend params "AcceptedSource: mismatched output_index in next_state refused" Reject txWrongIdx (contRed none (some inclDirect) 0)
      , spend params "ForcedSource: valid leaf output_index 0" Accept txFV (contRed (some (mkForcedSrc txFV hdrFV fMemV)) none 0)
      , spend params "ForcedSource: valid leaf negative output_index -1 refused" Reject txFVNeg (contRed (some (mkForcedSrc txFVNeg hdrFV fMemV)) none (-1))
      , spend params "ForcedSource: valid leaf wrong direction 1 refused" Reject txFVWrongDir (contRed (some (mkForcedSrc txFVWrongDir hdrFV fMemV)) none 0)
      , spend params "ForcedSource: non-empty prior state refused" Reject txFVPrior (contRed (some (mkForcedSrc txFVPrior hdrFV fMemV)) none 0)
      , spend params "ForcedSource: both forced_source and tx_inclusion Some refused" Reject txFV (contRed (some (mkForcedSrc txFV hdrFV fMemV)) (some inclDirect) 0)
      , spend params "ForcedSource: rejected leaf matching OutputBelowMinAda 0" Accept txFR0 (contRed (some (mkForcedSrc txFR0 hdrFR0 fMemR0)) none 0)
      , spend params "ForcedSource: rejected leaf claimed as direction 0 refused" Reject txFR0WrongDir (contRed (some (mkForcedSrc txFR0WrongDir hdrFR0 fMemR0)) none 0)
      , spend params "ForcedSource: rejected leaf mismatched index 1 vs 0 refused" Reject txFR0WrongIdx (contRed (some (mkForcedSrc txFR0WrongIdx hdrFR0 fMemR0)) none 1)
      , spend params "ForcedSource: rejected leaf negative OutputBelowMinAda -1 binds" Accept txFRNeg (contRed (some (mkForcedSrc txFRNeg hdrFRNeg fMemRNeg)) none (-1))
      , spend params "ForcedSource: rejected leaf negative index -2 vs -1 refused" Reject txFRNegBad (contRed (some (mkForcedSrc txFRNegBad hdrFRNeg fMemRNeg)) none (-2))
      , spend params "ForcedSource: rejected leaf huge OutputBelowMinAda binds" Accept txFRHuge (contRed (some (mkForcedSrc txFRHuge hdrFRHuge fMemRHuge)) none hugeIdx)
      , spend params "ForcedSource: unrelated rejection reason refused" Reject txFWR (contRed (some (mkForcedSrc txFWR hdrFWR fMemWR)) none 0)
      , spend params "ForcedSource: compound fault OutputBelowMinAda 1 at index 0 -> dir 0" Accept txFCompLaterMinAda (contRed (some (mkForcedSrc txFCompLaterMinAda hdrFLaterMinAda fMemLaterMinAda)) none 0)
      , spend params "ForcedSource: compound fault OutputAssetAccumulationLimit (0,0) at index 0 -> dir 0" Accept txFCompOutAsset (contRed (some (mkForcedSrc txFCompOutAsset hdrFOutAsset fMemOutAsset)) none 0)
      , spend params "ForcedSource: compound fault OutputAssetAccumulationLimit (0,0) at index 1 refused" Reject txFCompOutAssetEarlier (contRed (some (mkForcedSrc txFCompOutAssetEarlier hdrFOutAsset fMemOutAsset)) none 1)
      , spend params "ForcedSource: compound fault MintAssetAccumulationLimit 0 at index 0 -> dir 0" Accept txFCompMintAsset (contRed (some (mkForcedSrc txFCompMintAsset hdrFMintAsset fMemMintAsset)) none 0)
      , spend params "ForcedSource: compound fault ValueNotPreserved at index 0 -> dir 0" Accept txFCompValNotPres (contRed (some (mkForcedSrc txFCompValNotPres hdrFValNotPres fMemValNotPres)) none 0)
      , spend params "ForcedSource: compound fault ValueNotPreserved at negative index -1 refused" Reject txFCompValNotPresNeg (contRed (some (mkForcedSrc txFCompValNotPresNeg hdrFValNotPres fMemValNotPres)) none (-1))
      , spend params "ForcedSource: compound fault InputAssetAccumulationLimit (0,0) refused" Reject txFCompInAsset (contRed (some (mkForcedSrc txFCompInAsset hdrFInAsset fMemInAsset)) none 0)
      , -- ShapeOnly cases
        spend
          params
          "Args with fourth field"
          (ShapeOnly "forced_source, tx_inclusion and fault are read and checked as before; the trailing field is unread and reaches no output")
          txDirect
          (Constr 1 [Constr 0 [none, some inclDirect, Constr 0 [I 0], I 9]])
      , spend
          params
          "Args under constructor 1"
          (ShapeOnly "Args is a one-constructor record with no arm to select; all three fields are read and checked as before")
          txDirect
          (Constr 1 [Constr 1 [none, some inclDirect, Constr 0 [I 0]]])
      , spend
          params
          "fault with trailing field (canonical output reconstructed)"
          (ShapeOnly "MinAdaTx output_index is read and re-encoded into canonical Constr 0 [I output_index] in the written state")
          txDirect
          (Constr 1 [Constr 0 [none, some inclDirect, Constr 0 [I 0, I 9]]])
      , spend
          params
          "fault under constructor 1 (canonical output reconstructed)"
          (ShapeOnly "MinAdaTx is a one-constructor record; output_index is read and written as canonical Constr 0 [I output_index]")
          txDirect
          (Constr 1 [Constr 0 [none, some inclDirect, Constr 1 [I 0]]])
      ]
        <> cancelCases step1Params nameAcc none
        <> continueSkeleton

-- Step 02 cases ---------------------------------------------------------------

step2Params :: CurrencySymbol -> [Data]
step2Params thread = [B step03Hash, B (symbolBytes thread), B authPolicy]

yieldRefInWith :: ByteString -> ByteString -> Integer -> Maybe ScriptHash -> TxInInfo
yieldRefInWith pol role qty mScript =
  TxInInfo
    yieldRef
    ( TxOut
        (scriptAddress yieldScriptHash)
        (value 2_000_000 ([(cs pol, tn role, qty) | qty > 0]))
        NoOutputDatum
        mScript
    )

yieldRefIn :: TxInInfo
yieldRefIn = yieldRefInWith authPolicy minAdaTxYieldRole 1 (Just (ScriptHash (toBuiltin yieldScriptHash)))

step02Cases :: [Case]
step02Cases =
  let name = BS.pack cat4 <> hash28 0x5a
      params = step2Params threadCs
      yieldCred = ScriptCredential (ScriptHash (toBuiltin yieldScriptHash))
      inState = step02State "" False "" 0 0 txOne.tfTxId 0
      loopState = step02State (bytes 32 0xaa) True "" 0 0 txOne.tfTxId 0
      exitScan = step03Scan 0 (scanState txOne.tfTxId 0 canonicalOutput initCtrl outcomeScanning)
      exitAbsent = step03Absent 1
      dummyOpening = bodyOpening txOne.tfCompactNormal (Constr 0 [B (txOne.tfFields !! 2)])
      mkRed gBytes wBytes inIdx outIdx yIdx opening =
        Constr 1 [Constr 0 [B gBytes, B wBytes, I inIdx, I outIdx, I yIdx, opening]]
      mkTx inOpt outTarget outSt refs wds extraReds =
        emptyTx
          { inputs = [threadIn name (stepDatum inOpt)]
          , referenceInputs = refs
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , signatories = [prover]
          , withdrawals = wds
          , redeemers = extraReds
          }
      baseExitTx = mkTx (some inState) step03Hash exitScan [yieldRefIn] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]
      baseLoopTx = mkTx (some inState) ownScript loopState [yieldRefIn] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]
      run label expect tx yIdx =
        spend params label expect tx (mkRed "" "" (inputAt tx) 0 yIdx dummyOpening)
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseExitTx
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress step03Hash) tx)
             in mkRed "" "" i o (refAtIdx tx yieldRef) dummyOpening
          )
   in [ run "self-loop with valid 7-field step_02.State -> Accept" Accept baseLoopTx 0
      , run "exit to step_03 with MinAdaTxScan -> Accept" Accept baseExitTx 0
      , run "exit to step_03 with MinAdaTxAbsent -> Accept" Accept (mkTx (some inState) step03Hash exitAbsent [yieldRefIn] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , -- Critical D1 kept cast: exiting states cannot route back to step_02 (ownScript)
        run "self-loop with 2-field MinAdaTxScan refused" Reject (mkTx (some inState) ownScript exitScan [yieldRefIn] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , run "self-loop with 1-field MinAdaTxAbsent refused" Reject (mkTx (some inState) ownScript exitAbsent [yieldRefIn] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , run "self-loop with non-Bool grammar_complete refused" Reject (mkTx (some inState) ownScript (Constr 0 [B "", I 0, B "", I 0, I 0, B txOne.tfTxId, Constr 0 [I 0]]) [yieldRefIn] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , run "self-loop with 8-field State refused" Reject (mkTx (some inState) ownScript (Constr 0 [B "", boolD True, B "", I 0, I 0, B txOne.tfTxId, Constr 0 [I 0], I 9]) [yieldRefIn] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , run "self-loop with malformed fault (2 fields) refused" Reject (mkTx (some inState) ownScript (Constr 0 [B "", boolD True, B "", I 0, I 0, B txOne.tfTxId, Constr 0 [I 0, I 9]]) [yieldRefIn] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , run "wrong successor script (otherScript) refused" Reject (mkTx (some inState) otherScript exitScan [yieldRefIn] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , run "thread with no prior state (None) refused" Reject (mkTx none step03Hash exitScan [yieldRefIn] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , -- Yield handshake guards
        run "yield ref missing reference script refused" Reject (mkTx (some inState) step03Hash exitScan [yieldRefInWith authPolicy minAdaTxYieldRole 1 Nothing] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , run "yield ref wrong role token refused" Reject (mkTx (some inState) step03Hash exitScan [yieldRefInWith authPolicy "StateQueueCommitYield" 1 (Just (ScriptHash (toBuiltin yieldScriptHash)))] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , run "yield ref wrong auth policy refused" Reject (mkTx (some inState) step03Hash exitScan [yieldRefInWith (hash28 0x99) minAdaTxYieldRole 1 (Just (ScriptHash (toBuiltin yieldScriptHash)))] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , run "yield ref role token quantity 2 refused" Reject (mkTx (some inState) step03Hash exitScan [yieldRefInWith authPolicy minAdaTxYieldRole 2 (Just (ScriptHash (toBuiltin yieldScriptHash)))] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , run "yield ref second asset under auth policy refused" Reject (mkTx (some inState) step03Hash exitScan [TxInInfo yieldRef (TxOut (scriptAddress yieldScriptHash) (value 2_000_000 [(cs authPolicy, tn minAdaTxYieldRole, 1), (cs authPolicy, tn "extra", 1)]) NoOutputDatum (Just (ScriptHash (toBuiltin yieldScriptHash))))] [(yieldCred, 0)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , run "negative yield_to_ref_input_index -1 refused" Reject baseExitTx (-1)
      , run "past-end yield_to_ref_input_index 1 refused" Reject baseExitTx 1
      , run "missing yield withdrawal refused" Reject (mkTx (some inState) step03Hash exitScan [yieldRefIn] [] []) 0
      , run "wrong withdrawal script hash refused" Reject (mkTx (some inState) step03Hash exitScan [yieldRefIn] [(ScriptCredential (ScriptHash (toBuiltin otherScript)), 0)] [(Rewarding (ScriptCredential (ScriptHash (toBuiltin otherScript))), Constr 0 [])]) 0
      , run "non-zero yield withdrawal amount 1 refused" Reject (mkTx (some inState) step03Hash exitScan [yieldRefIn] [(yieldCred, 1)] [(Rewarding yieldCred, Constr 0 [])]) 0
      , -- ProvenRedundant L17: withdrawal present with no withdraw redeemer in redeemers map
        run
          "L17: zero withdrawal without explicit withdraw redeemer"
          (ProvenRedundant "L17: a withdrawal from a Plutus script has a redeemer (docs/cross-validator-facts.md, The yield's redeemer)")
          (mkTx (some inState) step03Hash exitScan [yieldRefIn] [(yieldCred, 0)] [])
          0
      , -- ShapeOnly cases
        spend
          params
          "Args with seventh field"
          (ShapeOnly "input_index, output_index and yield_to_ref_input_index are read and checked; the trailing field is unread and reaches no output")
          baseExitTx
          (Constr 1 [Constr 0 [B "", B "", I 0, I 0, I 0, dummyOpening, I 9]])
      , spend
          params
          "Args under constructor 1"
          (ShapeOnly "Args is a one-constructor record with no arm to select; all used indexes are read and checked as before")
          baseExitTx
          (Constr 1 [Constr 1 [B "", B "", I 0, I 0, I 0, dummyOpening]])
      , spend
          params
          "unread yield fields non-typed on step_02 alone"
          (ShapeOnly "grammar_checkpoint_bytes, walk_checkpoint_bytes and outputs_opening are read by step_02_yields.tx in the same tx, not by step_02")
          baseExitTx
          (Constr 1 [Constr 0 [I 0, I 0, I 0, I 0, I 0, I 0]])
      ]
        <> cancelCases step2Params name (some inState)
        <> continueSkeleton

-- Step 02 yield (withdraw) cases ----------------------------------------------

step2YieldParams :: [Data]
step2YieldParams = [B ownScript, B fpPolicy]

step02YieldCases :: [Case]
step02YieldCases =
  let name = BS.pack cat4 <> hash28 0x5b
      yieldCred = ScriptCredential (ScriptHash (toBuiltin yieldScriptHash))
      mkSpendRed gBytes wBytes outIdx opening =
        Constr 1 [Constr 0 [B gBytes, B wBytes, I 0, I outIdx, I 0, opening]]
      mkYieldTx inOpt outTarget outSt spendRed refs extraIns =
        emptyTx
          { inputs = threadIn name (stepDatum inOpt) : extraIns
          , referenceInputs = refs
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , withdrawals = [(yieldCred, 0)]
          , redeemers =
              [ (Spending ownRef, spendRed)
              , (Rewarding yieldCred, Constr 0 [])
              ]
          }
      reward label expect tx =
        Case
          { name = label
          , params = step2YieldParams
          , scriptContext = rewardingContext tx yieldCred
          , expect
          }
      -- Single-output field (txOne)
      f2One = txOne.tfFields !! 2
      openOneNorm = bodyOpening txOne.tfCompactNormal (Constr 0 [B f2One])
      openOneForc = bodyOpening txOne.tfCompactForced (Constr 0 [B f2One])
      gcOneDone = grammarCheckpoint txOne.tfTxId 2 (blake f2One) (toInteger (BS.length f2One)) 1 1 (toInteger (BS.length f2One))
      gcOneHash = grammarDigest gcOneDone
      gcOneInit = grammarCheckpoint txOne.tfTxId 2 (blake f2One) (toInteger (BS.length f2One)) 1 0 (toInteger (BS.length (arrayHeader 1)))
      gcOneInitHash = grammarDigest gcOneInit
      -- 35-output field (txMany) for multi-batch grammar (32 + 3) and walk skip (32 + 2)
      f2Many = txMany.tfFields !! 2
      openManyNorm = bodyOpening txMany.tfCompactNormal (Constr 0 [B f2Many])
      hdrManyLen = toInteger (BS.length (arrayHeader 35))
      offAfter32 = hdrManyLen + sum (toInteger . BS.length . encItem <$> take 32 outputs35)
      totalMany = toInteger (BS.length f2Many)
      gcMany32 = grammarCheckpoint txMany.tfTxId 2 (blake f2Many) totalMany 35 32 offAfter32
      gcMany32Hash = grammarDigest gcMany32
      gcManyDone = grammarCheckpoint txMany.tfTxId 2 (blake f2Many) totalMany 35 35 totalMany
      gcManyDoneHash = grammarDigest gcManyDone
      wcMany32 = walkCheckpoint txMany.tfTxId 2 totalMany 35 32 offAfter32
      wcMany32Hash = walkDigest wcMany32
      -- States for single-output field
      stNeg = step02State "" False "" 1 1 txOne.tfTxId (-1)
      stOneGramOpen = step02State "" False "" 0 0 txOne.tfTxId 0
      stOneGramDone = step02State gcOneHash True "" 0 0 txOne.tfTxId 0
      stOneForcDone = step02State gcOneHash True "" 1 1 txOne.tfTxId 0
      stOneAbsentAt1 = step02State gcOneHash True "" 1 1 txOne.tfTxId 1
      hugeIdx = 9_223_372_036_854_775_808
      stOneAbsentHuge = step02State gcOneHash True "" 1 1 txOne.tfTxId hugeIdx
      scanOne0 dir = step03Scan dir (scanState txOne.tfTxId 0 canonicalOutput initCtrl outcomeScanning)
      -- States for 35-output field
      stManyGramOpen = step02State "" False "" 0 0 txMany.tfTxId 34
      stManyGram32 = step02State gcMany32Hash False "" 0 0 txMany.tfTxId 34
      stManyGramDone = step02State gcManyDoneHash True "" 0 0 txMany.tfTxId 34
      stManyWalk32 = step02State gcManyDoneHash True wcMany32Hash 0 0 txMany.tfTxId 34
      stManyWalk32Abs = step02State gcManyDoneHash True wcMany32Hash 1 0 txMany.tfTxId 35
      scanMany34 = step03Scan 0 (scanState txMany.tfTxId 34 (outputs35 !! 34) initCtrl outcomeScanning)
      -- Second input at dispatcher_script_hash (must fail unique_dispatch!)
      secondDispatchIn = TxInInfo secondThreadRef (TxOut (scriptAddress ownScript) (value 2_000_000 [(threadCs, tn name, 1)]) (inline (stepDatum (some stOneGramDone))) Nothing)
      baseWalkTx = mkYieldTx (some stOneGramDone) step03Hash (scanOne0 0) (mkSpendRed gcOneDone "" 0 openOneNorm) [] [walletIn]
   in [ -- Accepting paths across all 5 branches
        reward "negative bad_output_index -1 short-circuits -> MinAdaTxAbsent" Accept (mkYieldTx (some stNeg) step03Hash (step03Absent 1) (mkSpendRed "" "" 0 (Constr 0 [B "", Constr 0 [B ""]])) [] [])
      , reward "grammar open (1 output): completes in 1 batch -> step_02 loop" Accept (mkYieldTx (some stOneGramOpen) ownScript stOneGramDone (mkSpendRed "" "" 0 openOneNorm) [] [])
      , reward "grammar open (35 outputs): batch 1 (0 -> 32, incomplete)" Accept (mkYieldTx (some stManyGramOpen) ownScript stManyGram32 (mkSpendRed "" "" 0 openManyNorm) [] [])
      , reward "grammar resume (35 outputs): batch 2 (32 -> 35, complete)" Accept (mkYieldTx (some stManyGram32) ownScript stManyGramDone (mkSpendRed gcMany32 "" 0 openManyNorm) [] [])
      , reward "walk open (1 output, index 0, accepted) -> MinAdaTxScan" Accept baseWalkTx
      , reward "walk open (1 output, index 0, forced rejection) -> MinAdaTxScan dir=1" Accept (mkYieldTx (some stOneForcDone) step03Hash (scanOne0 1) (mkSpendRed gcOneDone "" 0 openOneForc) [] [])
      , reward "walk open (1 output, index 1 == count) -> MinAdaTxAbsent" Accept (mkYieldTx (some stOneAbsentAt1) step03Hash (step03Absent 1) (mkSpendRed gcOneDone "" 0 openOneForc) [] [])
      , reward "walk open (1 output, huge index > count) -> MinAdaTxAbsent" Accept (mkYieldTx (some stOneAbsentHuge) step03Hash (step03Absent 1) (mkSpendRed gcOneDone "" 0 openOneForc) [] [])
      , reward "walk open (35 outputs, index 34): skips 32 -> step_02 loop" Accept (mkYieldTx (some stManyGramDone) ownScript stManyWalk32 (mkSpendRed gcManyDone "" 0 openManyNorm) [] [])
      , reward "walk resume (35 outputs, at 32, index 34) -> MinAdaTxScan" Accept (mkYieldTx (some stManyWalk32) step03Hash scanMany34 (mkSpendRed "" wcMany32 0 openManyNorm) [] [])
      , reward "walk resume (35 outputs, at 32, index 35 == count) -> MinAdaTxAbsent" Accept (mkYieldTx (some stManyWalk32Abs) step03Hash (step03Absent 1) (mkSpendRed "" wcMany32 0 openManyNorm) [] [])
      , -- unique_dispatch & context guards
        reward "zero inputs at dispatcher_script_hash refused" Reject (emptyTx {inputs = [walletIn], outputs = [nextOut step03Hash name (stepDatum (some (scanOne0 0)))], withdrawals = [(yieldCred, 0)], redeemers = [(Rewarding yieldCred, Constr 0 [])]})
      , reward "two inputs at dispatcher_script_hash refused (unique_dispatch)" Reject (mkYieldTx (some stOneGramDone) step03Hash (scanOne0 0) (mkSpendRed gcOneDone "" 0 openOneNorm) [] [secondDispatchIn])
      , reward "spend redeemer Cancel (arm 0) refused" Reject (mkYieldTx (some stOneGramDone) step03Hash (scanOne0 0) (Constr 0 [I 0, I 0]) [] [])
      , reward "spent datum with None state refused" Reject (mkYieldTx none step03Hash (scanOne0 0) (mkSpendRed gcOneDone "" 0 openOneNorm) [] [])
      , reward "next output with None state refused" Reject (emptyTx {inputs = [threadIn name (stepDatum (some stOneGramDone))], outputs = [nextOut step03Hash name (stepDatum none)], withdrawals = [(yieldCred, 0)], redeemers = [(Spending ownRef, mkSpendRed gcOneDone "" 0 openOneNorm), (Rewarding yieldCred, Constr 0 [])]})
      , reward "next output without inline datum refused" Reject (emptyTx {inputs = [threadIn name (stepDatum (some stOneGramDone))], outputs = [TxOut (scriptAddress step03Hash) (value threadLovelace [(threadCs, tn name, 1)]) NoOutputDatum Nothing], withdrawals = [(yieldCred, 0)], redeemers = [(Spending ownRef, mkSpendRed gcOneDone "" 0 openOneNorm), (Rewarding yieldCred, Constr 0 [])]})
      , reward "out-of-range output_index refused" Reject (mkYieldTx (some stOneGramDone) step03Hash (scanOne0 0) (mkSpendRed gcOneDone "" 1 openOneNorm) [] [])
      , -- Grammar & walk branch guards
        reward "grammar step with non-empty walk_checkpoint_hash refused" Reject (mkYieldTx (some (step02State "" False (bytes 32 0x11) 0 0 txOne.tfTxId 0)) ownScript stOneGramDone (mkSpendRed "" "" 0 openOneNorm) [] [])
      , reward "grammar open with non-empty grammar_checkpoint_bytes refused" Reject (mkYieldTx (some stOneGramOpen) ownScript stOneGramDone (mkSpendRed "x" "" 0 openOneNorm) [] [])
      , reward "grammar resume with mismatched checkpoint bytes refused" Reject (mkYieldTx (some stManyGram32) ownScript stManyGramDone (mkSpendRed gcManyDone "" 0 openManyNorm) [] [])
      , reward "grammar step routed to step_03 instead of dispatcher refused" Reject (mkYieldTx (some stOneGramOpen) step03Hash stOneGramDone (mkSpendRed "" "" 0 openOneNorm) [] [])
      , reward "grammar step routed to key address refused" Reject (emptyTx {inputs = [threadIn name (stepDatum (some stOneGramOpen))], outputs = [TxOut wallet (value threadLovelace [(threadCs, tn name, 1)]) (inline (stepDatum (some stOneGramDone))) Nothing], withdrawals = [(yieldCred, 0)], redeemers = [(Spending ownRef, mkSpendRed "" "" 0 openOneNorm), (Rewarding yieldCred, Constr 0 [])]})
      , reward "walk open with non-empty walk_checkpoint_bytes refused" Reject (mkYieldTx (some stOneGramDone) step03Hash (scanOne0 0) (mkSpendRed gcOneDone "x" 0 openOneNorm) [] [])
      , reward "walk open with incomplete grammar checkpoint refused" Reject (mkYieldTx (some (step02State gcOneInitHash True "" 0 0 txOne.tfTxId 0)) step03Hash (scanOne0 0) (mkSpendRed gcOneInit "" 0 openOneNorm) [] [])
      , reward "walk resume with mismatched walk checkpoint bytes refused" Reject (mkYieldTx (some stManyWalk32) step03Hash scanMany34 (mkSpendRed "" gcMany32 0 openManyNorm) [] [])
      , reward "walk resume with bad_output_index < walk_next_item_index refused" Reject (mkYieldTx (some (step02State gcManyDoneHash True wcMany32Hash 0 0 txMany.tfTxId 10)) step03Hash scanMany34 (mkSpendRed "" wcMany32 0 openManyNorm) [] [])
      , reward "walk skip (>= 32) routed to step_03 instead of dispatcher refused" Reject (mkYieldTx (some stManyGramDone) step03Hash stManyWalk32 (mkSpendRed gcManyDone "" 0 openManyNorm) [] [])
      , reward "claiming MinAdaTxAbsent on in-range output 0 refused" Reject (mkYieldTx (some stOneGramDone) step03Hash (step03Absent 0) (mkSpendRed gcOneDone "" 0 openOneNorm) [] [])
      , reward "claiming MinAdaTxAbsent before grammar certification refused" Reject (mkYieldTx (some (step02State "" False "" 1 1 txOne.tfTxId 1)) step03Hash (step03Absent 1) (mkSpendRed "" "" 0 openOneForc) [] [])
      , reward "substituted field commitment refused" Reject (mkYieldTx (some stOneGramDone) step03Hash (scanOne0 0) (mkSpendRed gcOneDone "" 0 (bodyOpening txOne.tfCompactNormal (Constr 0 [B (fieldOf [malformedOutput])]))) [] [])
      , reward "wrong direction in MinAdaTxScan refused" Reject (mkYieldTx (some stOneGramDone) step03Hash (scanOne0 1) (mkSpendRed gcOneDone "" 0 openOneNorm) [] [])
      , reward "wrong direction in MinAdaTxAbsent refused" Reject (mkYieldTx (some stNeg) step03Hash (step03Absent 0) (mkSpendRed "" "" 0 (Constr 0 [B "", Constr 0 [B ""]])) [] [])
      , -- ShapeOnly cases
        reward
          "YieldRedeemer under constructor 1"
          (ShapeOnly "the rewarding handler never reads its own fieldless YieldRedeemer")
          baseWalkTx {redeemers = [(Spending ownRef, mkSpendRed gcOneDone "" 0 openOneNorm), (Rewarding yieldCred, Constr 1 [])]}
      , reward
          "YieldRedeemer as integer 9"
          (ShapeOnly "the rewarding handler never reads its own fieldless YieldRedeemer")
          baseWalkTx {redeemers = [(Spending ownRef, mkSpendRed gcOneDone "" 0 openOneNorm), (Rewarding yieldCred, I 9)]}
      , reward
          "step_02 Args with seventh field"
          (ShapeOnly "all six step_02 Args fields used by step_02 and step_02_yields.tx are read and checked; the trailing field is unread and reaches no output")
          (mkYieldTx (some stOneGramDone) step03Hash (scanOne0 0) (Constr 1 [Constr 0 [B gcOneDone, B "", I 0, I 0, I 0, openOneNorm, I 9]]) [] [])
      ]

yieldElseCases :: [Case]
yieldElseCases =
  let own = CurrencySymbol (toBuiltin yieldScriptHash)
      cert = TxCertRegStaking (ScriptCredential (ScriptHash (toBuiltin yieldScriptHash))) Nothing
      redeemer = Constr 0 []
   in [ Case "minting purpose" step2YieldParams (mintingContext (emptyTx {mint = [(own, tn "t", 1)], redeemers = [(Minting own, redeemer)]}) own) Reject
      , Case "spending purpose" step2YieldParams (spendingContext (emptyTx {inputs = [TxInInfo ownRef (TxOut (scriptAddress yieldScriptHash) (adaValue 2_000_000) (inline (I 0)) Nothing)], redeemers = [(Spending ownRef, redeemer)]}) ownRef) Reject
      , Case "certifying purpose" step2YieldParams (certifyingContext (emptyTx {certs = [cert], redeemers = [(Certifying 0 cert, redeemer)]}) 0) Reject
      ]

-- Step 03 cases ---------------------------------------------------------------

step3Params :: CurrencySymbol -> [Data]
step3Params thread = [B step04Hash, B (symbolBytes thread)]

step03Cases :: [Case]
step03Cases =
  let name = BS.pack cat4 <> hash28 0x5c
      params = step3Params threadCs
      mkRed win inIdx outIdx = Constr 1 [Constr 0 [B win, I inIdx, I outIdx]]
      mkTx inSt outTarget outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      run label expect inSt outTarget outSt win =
        let tx = mkTx inSt outTarget outSt
         in spend params label expect tx (mkRed win (inputAt tx) (outputAtAddr (scriptAddress outTarget) tx))
      -- 1. 41B canonical output completes in 1 batched tx (3 steps -> MinAdaTxDescriptor)
      stCanonInit = step03Scan 0 (scanState txOne.tfTxId 0 canonicalOutput initCtrl outcomeScanning)
      stCanonDesc = step03Descriptor 0 41 5_000_000
      -- 2. Multi-asset distinctAscendingOutput (8 steps = 4 + 4!)
      -- After 4 steps (req -> val -> pol1 -> asset1): stage 3, cursor 75, valSize 41, polRem 2, assetRem 1, polAssetCur 1, currPol policy1, prevAsset 01, assetCount 1
      leafP1A1 = assetLeaf policy1 (hex "410101")
      distAfter4 =
        initCtrl
          { cStage = 3
          , cCursor = 75
          , cEntries = 2
          , cAddr = multiAssetAddr
          , cCoin = 2_000_000
          , cValSize = 41
          , cPolRem = 2
          , cAssetRem = 1
          , cPolAssetCur = 1
          , cCurrPol = policy1
          , cPrevAsset = "\x01"
          , cAssetCount = 1
          , cPeaks = [(0, leafP1A1)]
          }
      stDistInit = step03Scan 1 (scanState txOne.tfTxId 0 distinctAscendingOutput initCtrl outcomeScanning)
      stDistMid = step03Scan 1 (scanState txOne.tfTxId 0 distinctAscendingOutput distAfter4 outcomeScanning)
      stDistDesc = step03Descriptor 1 112 2_000_000
      -- 3. Multi-chunk datum output (4245B, 2 chunks): exercises stage 4->5 stop, chunk 0->1 stop, stage 5->4 stop, finish_v1!
      bigDatum = "\x9f" <> BS.replicate 4198 0x00 <> "\xff"
      bigOut = datumOutput bigDatum
      bigDOff = datumOffsetOf bigDatum
      bigDLen = toInteger (BS.length bigDatum)
      bigChunk0 = BS.take 4095 bigOut
      bigChunk1 = BS.drop 4095 bigOut
      bigAfterKey2 =
        initCtrl
          { cStage = 5
          , cCursor = bigDOff
          , cEntries = 3
          , cOptCount = 1
          , cAddr = canonicalAddr
          , cCoin = 5_000_000
          , cValSize = 5
          , cDatumOff = bigDOff
          , cDatumLen = bigDLen
          , cPayRem = bigDLen
          }
      bigAfterChunk0 =
        bigAfterKey2
          { cCursor = 4095
          , cPayRem = bigDLen - (4095 - bigDOff)
          }
      bigBeforeFinish =
        bigAfterKey2
          { cStage = 4
          , cCursor = bigDOff + bigDLen
          , cPayRem = 0
          }
      stBigInit = step03Scan 0 (scanState txOne.tfTxId 0 bigOut initCtrl outcomeScanning)
      stBigKey2 = step03Scan 0 (scanState txOne.tfTxId 0 bigOut bigAfterKey2 outcomeScanning)
      stBigChunk0 = step03Scan 0 (scanState txOne.tfTxId 0 bigOut bigAfterChunk0 outcomeScanning)
      stBigBeforeFin = step03Scan 0 (scanState txOne.tfTxId 0 bigOut bigBeforeFinish outcomeScanning)
      stBigDesc = step03Descriptor 0 (toInteger (BS.length bigOut)) 5_000_000
      -- 4. Malformed & mid-batch non-canonical outputs
      stMalInit = step03Scan 0 (scanState txOne.tfTxId 0 malformedOutput initCtrl outcomeScanning)
      stRepAssetInit = step03Scan 0 (scanState txOne.tfTxId 0 repeatedAssetOutput initCtrl outcomeScanning)
      stMalInitRej = step03Scan 1 (scanState txOne.tfTxId 0 malformedOutput initCtrl outcomeScanning)
      stRepAssetInitRej = step03Scan 1 (scanState txOne.tfTxId 0 repeatedAssetOutput initCtrl outcomeScanning)
      stRepAssetMidRej = step03Scan 1 (scanState txOne.tfTxId 0 repeatedAssetOutput (distAfter4 {cPolRem = 1}) outcomeScanning)
      stEmptyInitRej = step03Scan 1 (scanState txOne.tfTxId 0 "" initCtrl outcomeScanning)
      -- Finish failure: 3-entry output missing its optional field at cursor == itemLength
      missingOptCtrl =
        initCtrl
          { cStage = 4
          , cCursor = 41
          , cEntries = 3
          , cOptCount = 0
          , cAddr = canonicalAddr
          , cCoin = 5_000_000
          , cValSize = 5
          }
      stFinFailRej = step03Scan 1 (scanState txOne.tfTxId 0 canonicalOutput missingOptCtrl outcomeScanning)
      stFinFailAcc = step03Scan 0 (scanState txOne.tfTxId 0 canonicalOutput missingOptCtrl outcomeScanning)
      -- 5. Exact min-Ada floor boundaries (41B -> 866,310; 16384B -> 71,304,640)
      floor41 = minAdaFloor 41
      floorMax = minAdaFloor 16_384
      -- Continue skeleton on a MinAdaTxDescriptor exit tx (ownScript -> step04Hash)
      baseDescTx = mkTx (step03Descriptor 0 41 (floor41 - 1)) step04Hash predicateAuthenticated
      baseFinTx = mkTx stBigBeforeFin ownScript stBigDesc
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseDescTx
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress step04Hash) tx)
             in mkRed "" i o
          )
   in [ -- Arm 0: MinAdaTxScan batched scan
        run "scan: 41B canonical output completes in 1 batch (3 steps) -> MinAdaTxDescriptor" Accept stCanonInit ownScript stCanonDesc canonicalOutput
      , run "scan: multi-asset batch 1 caps at 4 steps -> MinAdaTxScan" Accept stDistInit ownScript stDistMid distinctAscendingOutput
      , run "scan: multi-asset batch 2 finishes 4 steps -> MinAdaTxDescriptor" Accept stDistMid ownScript stDistDesc distinctAscendingOutput
      , run "scan: multi-chunk batch 1 stops at stage 4 -> 5 transition" Accept stBigInit ownScript stBigKey2 bigOut
      , run "scan: multi-chunk batch 2 stops at chunk 0 -> 1 crossing" Accept stBigKey2 ownScript stBigChunk0 bigChunk0
      , run "scan: multi-chunk batch 3 stops at stage 5 -> 4 transition" Accept stBigChunk0 ownScript stBigBeforeFin bigChunk1
      , run "scan: multi-chunk batch 4 finish_v1 with empty window -> MinAdaTxDescriptor" Accept stBigBeforeFin ownScript stBigDesc ""
      , run "scan: malformed output (outcome_non_canonical) refused" Reject stMalInit ownScript stCanonDesc malformedOutput
      , run "scan: mid-batch non-canonical (repeated asset) refused" Reject stRepAssetInit ownScript stDistDesc repeatedAssetOutput
      , run "scan: dir=1 malformed output exits cleanly -> step_04" Accept stMalInitRej step04Hash predicateAuthenticated malformedOutput
      , run "scan: dir=1 repeated-asset batch 1 advances 4 canonical steps -> MinAdaTxScan" Accept stRepAssetInitRej ownScript stRepAssetMidRej repeatedAssetOutput
      , run "scan: dir=1 mid-batch non-canonical (repeated asset on step 5) exits cleanly -> step_04" Accept stRepAssetMidRej step04Hash predicateAuthenticated repeatedAssetOutput
      , run "scan: dir=1 empty 0-byte output exits cleanly -> step_04" Accept stEmptyInitRej step04Hash predicateAuthenticated ""
      , run "scan: dir=1 finish failure exits cleanly -> step_04" Accept stFinFailRej step04Hash predicateAuthenticated ""
      , run "scan: dir=0 finish failure refused even routing to step_04" Reject stFinFailAcc step04Hash predicateAuthenticated ""
      , run "scan: dir=1 malformed output routed to ownScript refused" Reject stMalInitRej ownScript predicateAuthenticated malformedOutput
      , run "scan: substituted window refused" Reject stCanonInit ownScript stCanonDesc malformedOutput
      , run "scan: short window refused" Reject stCanonInit ownScript stCanonDesc (BS.take 20 canonicalOutput)
      , run "scan: oversized window refused" Reject stCanonInit ownScript stCanonDesc (canonicalOutput <> "\x00")
      , run "scan: MinAdaTxDescriptor routed to step_04 instead of ownScript refused" Reject stCanonInit step04Hash stCanonDesc canonicalOutput
      , run "scan: forged lovelace in MinAdaTxDescriptor refused" Reject stCanonInit ownScript (step03Descriptor 0 41 4_999_999) canonicalOutput
      , run "scan: forged total_length in MinAdaTxDescriptor refused" Reject stCanonInit ownScript (step03Descriptor 0 42 5_000_000) canonicalOutput
      , run "scan: input scan already canonical (outcome 1) refused" Reject (step03Scan 0 (scanState txOne.tfTxId 0 canonicalOutput (initCtrl {cStage = 7, cCursor = 41, cEntries = 2, cAddr = canonicalAddr, cCoin = 5_000_000, cValSize = 5}) outcomeCanonical)) ownScript stCanonDesc canonicalOutput
      , -- Arm 1: MinAdaTxDescriptor exact floor boundaries
        run "descriptor: accepted (dir=0) at floor - 1 (866309) convicts -> step_04" Accept (step03Descriptor 0 41 (floor41 - 1)) step04Hash predicateAuthenticated ""
      , run "descriptor: accepted (dir=0) at exact floor (866310) refused" Reject (step03Descriptor 0 41 floor41) step04Hash predicateAuthenticated ""
      , run "descriptor: accepted (dir=0) at floor + 1 (866311) refused" Reject (step03Descriptor 0 41 (floor41 + 1)) step04Hash predicateAuthenticated ""
      , run "descriptor: forced rejection (dir=1) at exact floor (866310) convicts -> step_04" Accept (step03Descriptor 1 41 floor41) step04Hash predicateAuthenticated ""
      , run "descriptor: forced rejection (dir=1) at floor + 1 (866311) convicts -> step_04" Accept (step03Descriptor 1 41 (floor41 + 1)) step04Hash predicateAuthenticated ""
      , run "descriptor: forced rejection (dir=1) at floor - 1 (866309) refused" Reject (step03Descriptor 1 41 (floor41 - 1)) step04Hash predicateAuthenticated ""
      , run "descriptor: max 16384B accepted at floor - 1 (71304639) convicts" Accept (step03Descriptor 0 16_384 (floorMax - 1)) step04Hash predicateAuthenticated ""
      , run "descriptor: max 16384B forced rejection at exact floor (71304640) convicts" Accept (step03Descriptor 1 16_384 floorMax) step04Hash predicateAuthenticated ""
      , run "descriptor: max 16384B accepted at exact floor (71304640) refused" Reject (step03Descriptor 0 16_384 floorMax) step04Hash predicateAuthenticated ""
      , run "descriptor: max 16384B forced rejection at floor - 1 (71304639) refused" Reject (step03Descriptor 1 16_384 (floorMax - 1)) step04Hash predicateAuthenticated ""
      , run "descriptor: invalid direction 2 refused" Reject (step03Descriptor 2 41 (floor41 - 1)) step04Hash predicateAuthenticated ""
      , run "descriptor: invalid direction -1 refused" Reject (step03Descriptor (-1) 41 (floor41 - 1)) step04Hash predicateAuthenticated ""
      , run "descriptor: routed to ownScript instead of step_04 refused" Reject (step03Descriptor 0 41 (floor41 - 1)) ownScript predicateAuthenticated ""
      , run "descriptor: wrong output state (Constr 1 []) refused" Reject (step03Descriptor 0 41 (floor41 - 1)) step04Hash (Constr 1 []) ""
      , -- Arm 2: MinAdaTxAbsent
        run "absent: forced rejection (dir=1) convicts -> step_04" Accept (step03Absent 1) step04Hash predicateAuthenticated ""
      , run "absent: accepted (dir=0) refused" Reject (step03Absent 0) step04Hash predicateAuthenticated ""
      , run "absent: invalid direction 2 refused" Reject (step03Absent 2) step04Hash predicateAuthenticated ""
      , run "absent: routed to ownScript instead of step_04 refused" Reject (step03Absent 1) ownScript predicateAuthenticated ""
      , run "absent: wrong output state (Constr 1 []) refused" Reject (step03Absent 1) step04Hash (Constr 1 []) ""
      , -- ShapeOnly cases
        spend
          params
          "Args with fourth field"
          (ShapeOnly "window, input_index and output_index are read and checked as before; the trailing field is unread and reaches no output")
          baseDescTx
          (Constr 1 [Constr 0 [B "", I 0, I 0, I 9]])
      , spend
          params
          "Args under constructor 1"
          (ShapeOnly "Args is a one-constructor record with no arm to select; all used fields are read and checked as before")
          baseDescTx
          (Constr 1 [Constr 1 [B "", I 0, I 0]])
      , spend
          params
          "descriptor arm with non-bytes window"
          (ShapeOnly "MinAdaTxDescriptor reads no byte of window and writes no window byte to any output")
          baseDescTx
          (Constr 1 [Constr 0 [I 0, I 0, I 0]])
      , spend
          params
          "finish_v1 scan step with non-bytes window"
          (ShapeOnly "finish_v1 at stage 4 with cursor == item_length reads no byte of window and writes no window byte to any output")
          baseFinTx
          (Constr 1 [Constr 0 [I 0, I 0, I 0]])
      ]
        <> cancelCases step3Params name (some stCanonInit)
        <> continueSkeleton

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "min_ada"
    [ differentialPort ledger "fraud_proofs/min_ada/step_01.main.spend" step01Cases
    , differentialPort ledger "fraud_proofs/min_ada/step_01.main.else" (purposeCases (step1Params threadCs))
    , differentialPort ledger "fraud_proofs/min_ada/step_02.main.spend" step02Cases
    , differentialPort ledger "fraud_proofs/min_ada/step_02.main.else" (purposeCases (step2Params threadCs))
    , differentialPort ledger "fraud_proofs/min_ada/step_02_yields.tx.withdraw" step02YieldCases
    , differentialPort ledger "fraud_proofs/min_ada/step_02_yields.tx.else" yieldElseCases
    , differentialPort ledger "fraud_proofs/min_ada/step_03.main.spend" step03Cases
    , differentialPort ledger "fraud_proofs/min_ada/step_03.main.else" (purposeCases (step3Params threadCs))
    ]
