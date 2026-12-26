{-# LANGUAGE OverloadedStrings #-}

{- | Differential tests against @onchain/aiken/plutus.json@ for all 12
remaining ledger-output descriptor and non-datum proof stage withdraw yield
validators (24 handlers @.withdraw@ + @.else@).
-}
module Validators.FaultProofs.ValidationTraceLoRest (tests) where

import Data.Bits (shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word64)
import Kernels.LoProof1Model (
  SeqM (..),
  SumM (..),
  assetLeafHashM,
  assetPol1,
  baseAddrFixture,
  blake224FinalCV,
  blake256,
  boundedItemCommitmentM,
  cborBytes,
  cborUint,
  chunkProofAt,
  emptyPairSeqM,
  encodeRawFrameM,
  entProtAddr,
  entUnprotAddr,
  h28,
  h32,
  initChaining224,
  initialScanCtrl,
  mapSumM,
  mkBlake224Ctrl,
  mkNativeCtrl,
  mkProofCtrl,
  mkScanCtrl,
  mkSpanWin,
  mkValueCtrl,
  nativeRefFixture,
  nativeRefOutput,
  nativeScriptPayload,
  noRefFixture,
  noRefOutput,
  peaksOfM,
  smallDatumFixture,
  smallDatumOutput,
  smallRefFixture,
  smallRefOutput,
  sumD,
  withAllFacts,
 )
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  dataToBuiltinData,
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx (
  Tx (..),
  adaValue,
  emptyTx,
  mintingContext,
  rewardingContext,
  spendingContext,
 )

-- Shared yield transaction builders --------------------------------------------

dispatcherHash, otherDispatcherHash :: ScriptHash
dispatcherHash = ScriptHash (toBuiltin (h28 0xa1))
otherDispatcherHash = ScriptHash (toBuiltin (h28 0xa2))

yieldCred :: Credential
yieldCred = ScriptCredential (ScriptHash (toBuiltin (h28 0xb1)))

dispatcherListD :: Data
dispatcherListD = List [B (h28 0xa1)]

-- | Valid @StepDatum { prover, state: Some(PreparedResolution) }@ for descriptor yields.
dummyState :: Data
dummyState =
  Constr
    0
    [ I 1
    , B (h32 1)
    , B (h32 2)
    , B (h32 3)
    , B (h32 4)
    , Constr 0 []
    , B (h32 5)
    , Constr 0 []
    , I 0
    , B (h32 6)
    , I 0
    , I 0
    , Constr 0 []
    , B ""
    ]

dummyPrepState :: Data
dummyPrepState = Constr 0 [I 1, Constr 0 [I 1, dummyState, B (h32 7), B (h32 8)], B (h32 9)]

dummyTransition :: Data
dummyTransition = Constr 0 [B "", dummyState]

descInlineDatum :: OutputDatum
descInlineDatum = OutputDatum (Datum (dataToBuiltinData (Constr 0 [B (h28 0xbb), Constr 0 [dummyPrepState]])))

stepInlineDatum :: OutputDatum
stepInlineDatum = OutputDatum (Datum (dataToBuiltinData (Constr 0 [])))

mkDispIn :: TxOutRef -> ScriptHash -> OutputDatum -> TxInInfo
mkDispIn ref sh od =
  TxInInfo
    { txInInfoOutRef = ref
    , txInInfoResolved =
        TxOut
          { txOutAddress = Address (ScriptCredential sh) Nothing
          , txOutValue = adaValue 2_000_000
          , txOutDatum = od
          , txOutReferenceScript = Nothing
          }
    }

mkYieldCaseRaw :: String -> Expect -> [(TxOutRef, ScriptHash, OutputDatum, Data)] -> Case
mkYieldCaseRaw lbl ex dispIns =
  let ins = [mkDispIn r sh od | (r, sh, od, _) <- dispIns]
      reds = [(Spending r, rd) | (r, _, _, rd) <- dispIns] <> [(Rewarding yieldCred, Constr 0 [])]
      tx =
        emptyTx
          { inputs = ins
          , withdrawals = [(yieldCred, 0)]
          , redeemers = reds
          }
   in Case lbl [dispatcherListD] (rewardingContext tx yieldCred) ex

mkDescCase :: String -> Expect -> ByteString -> ByteString -> Data -> Data -> Case
mkDescCase lbl ex descCbor ctrlCbor valSumD datSumOptD =
  let ref0 = TxOutRef (TxId (toBuiltin (h32 0x31))) 0
      red =
        Constr
          1
          [ Constr
              0
              [ I 0
              , I 0
              , dummyTransition
              , B descCbor
              , B ""
              , B ctrlCbor
              , valSumD
              , datSumOptD
              , List [I 0]
              , List [I 0]
              ]
          ]
   in mkYieldCaseRaw lbl ex [(ref0, dispatcherHash, descInlineDatum, red)]

mkStageCase :: String -> Expect -> Data -> ByteString -> ByteString -> Integer -> Case
mkStageCase lbl ex witD preCbor nextCbor role =
  let ref0 = TxOutRef (TxId (toBuiltin (h32 0x31))) 0
      red =
        Constr
          1
          [ Constr
              0
              [ I 0
              , I 0
              , Constr 0 []
              , witD
              , B preCbor
              , B nextCbor
              , Constr 1 []
              , I role
              , List []
              ]
          ]
   in mkYieldCaseRaw lbl ex [(ref0, dispatcherHash, stepInlineDatum, red)]

mkElseCases :: [Case]
mkElseCases =
  let ref0 = TxOutRef (TxId (toBuiltin (h32 0x41))) 0
      cs = CurrencySymbol (toBuiltin (h28 0xc1))
      spendTx =
        emptyTx
          { inputs = [mkDispIn ref0 dispatcherHash stepInlineDatum]
          , redeemers = [(Spending ref0, Constr 0 [])]
          }
      mintTx =
        emptyTx
          { mint = [(cs, TokenName (toBuiltin ("t" :: ByteString)), 1)]
          , redeemers = [(Minting cs, Constr 0 [])]
          }
   in [ Case "else: spending rejected" [dispatcherListD] (spendingContext spendTx ref0) Reject
      , Case "else: minting rejected" [dispatcherListD] (mintingContext mintTx cs) Reject
      ]

yieldGroup ::
  Ledger ->
  Text ->
  [Case] ->
  TestTree
yieldGroup ledger baseTitle withdrawCases =
  testGroup
    (Text.unpack baseTitle)
    [ differentialPort ledger (baseTitle <> ".withdraw") withdrawCases
    , differentialPort ledger (baseTitle <> ".else") mkElseCases
    ]

-- Small local model helpers for value_fold & blake224 working value ------------

shortBytesSumLocal :: ByteString -> SumM
shortBytesSumLocal bs =
  let n = toInteger (BS.length bs)
      cl = (if n < 24 then 1 else 2) + n
      m = 4 + if n == 0 then 1 else (n - 1) `div` 8 + 1
      chunkR = blake256 ("MidgardCekBlobChunkV1" <> cborBytes bs)
      r = blake256 ("MidgardCekDataNodeV1\x85\x05\x58\x20" <> chunkR <> cborUint n <> cborUint cl <> cborUint m)
   in SumM r cl m

uintSumLocal :: Integer -> SumM
uintSumLocal n =
  let cbor = cborUint n
      cl = toInteger (BS.length cbor)
      r = blake256 ("MidgardCekDataNodeV1\x84\x04\x58\x20" <> blake256 ("MidgardCekBlobChunkV1" <> cborBytes cbor) <> cborUint cl <> cborUint 5)
   in SumM r cl 5

prependPairLocal :: SumM -> SumM -> SeqM -> SeqM
prependPairLocal k v q =
  let l = sqLen q + 1
      c = smCbor k + smCbor v + sqCbor q
      m = smMem k + smMem v + sqMem q
      r =
        blake256
          ( "MidgardCekDataPairNodeV1\x8a\x58\x20"
              <> smRoot k
              <> cborUint (smCbor k)
              <> cborUint (smMem k)
              <> "\x58\x20"
              <> smRoot v
              <> cborUint (smCbor v)
              <> cborUint (smMem v)
              <> "\x58\x20"
              <> sqRoot q
              <> cborUint l
              <> cborUint c
              <> cborUint m
          )
   in SeqM r l c m

ivWords :: [Word64]
ivWords =
  [ 0x6a09e667f3bcc908
  , 0xbb67ae8584caa73b
  , 0x3c6ef372fe94f82b
  , 0xa54ff53a5f1d36f1
  , 0x510e527fade682d1
  , 0x9b05688c2b3e6c1f
  , 0x1f83d9abfb41bd6b
  , 0x5be0cd19137e2179
  ]

putLE64 :: Word64 -> ByteString
putLE64 w = BS.pack [fromIntegral ((w `shiftR` (8 * i)) .&. 0xff) | i <- [0 .. 7]]

blake224InitWorking :: ByteString -> Integer -> Bool -> ByteString
blake224InitWorking cv compressed isFinal =
  let t0 = fromInteger (compressed .&. 0xffffffffffffffff) :: Word64
      t1 = fromInteger (compressed `shiftR` 64) :: Word64
      tailWords =
        [ ivWords !! 0
        , ivWords !! 1
        , ivWords !! 2
        , ivWords !! 3
        , (ivWords !! 4) `xor` t0
        , (ivWords !! 5) `xor` t1
        , if isFinal then (ivWords !! 6) `xor` 0xffffffffffffffff else ivWords !! 6
        , ivWords !! 7
        ]
   in cv <> mconcat (fmap putLE64 tailWords)

-- 4 Descriptor yield test groups -----------------------------------------------

descriptorTests :: Ledger -> [TestTree]
descriptorTests ledger =
  let (noRefCD, noRefW, noRefCbor, noRefDescD, noRefDescCbor, noRefValSum) = noRefFixture
      (smallRefCD, smallRefW, smallRefCbor, smallRefDescD, smallRefDescCbor, smallRefValSum, _, _) = smallRefFixture
      (smallDatCD, smallDatW, smallDatCbor, smallDatDescD, smallDatDescCbor, smallDatValSum, smallDatSum) = smallDatumFixture
      (_, _, natRefCbor, _, natRefDescCbor, natRefValSum) = nativeRefFixture
      (baseCD, baseW, _, baseDescD, baseDescCbor, baseValSum) = baseAddrFixture
      (_, noRefWAll, noRefCborAll, _, _, _, _) = withAllFacts noRefW noRefDescCbor noRefDescD noRefCD noRefValSum Nothing
      noRefCborBadF3 = encodeRawFrameM (take 16 noRefWAll <> [Constr 0 [B (h32 0xee)]])
      (_, _, smallRefCborAll, _, _, _, _) = withAllFacts smallRefW smallRefDescCbor smallRefDescD smallRefCD smallRefValSum Nothing
      (_, _, smallDatCborAll, _, _, _, _) = withAllFacts smallDatW smallDatDescCbor smallDatDescD smallDatCD smallDatValSum (Just smallDatSum)
      (_, _, baseCborAll, _, _, _, _) = withAllFacts baseW baseDescCbor baseDescD baseCD baseValSum Nothing
      (_, _, nonTermCbor) = mkProofCtrl 0 0 10 (h32 1) initialScanCtrl Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      wrongSum = SumM (h32 0xee) 1 4

      ref0 = TxOutRef (TxId (toBuiltin (h32 0x31))) 0
      ref1 = TxOutRef (TxId (toBuiltin (h32 0x32))) 0
      redNoRef = Constr 1 [Constr 0 [I 0, I 0, dummyTransition, B noRefDescCbor, B "", B noRefCbor, sumD noRefValSum, Constr 1 [], List [I 0], List [I 0]]]
      dupDispCase =
        mkYieldCaseRaw
          "rejects duplicate dispatcher inputs"
          Reject
          [(ref0, dispatcherHash, descInlineDatum, redNoRef), (ref1, dispatcherHash, descInlineDatum, redNoRef)]
      redBadValShape = Constr 1 [Constr 0 [I 0, I 0, dummyTransition, B noRefDescCbor, B "", B noRefCbor, I 0, Constr 1 [], List [I 0], List [I 0]]]
      badValShapeCase =
        mkYieldCaseRaw
          "rejects malformed value_summary shape"
          Reject
          [(ref0, dispatcherHash, descInlineDatum, redBadValShape)]
      redBadDescD = Constr 1 [Constr 0 [I 0, I 0, dummyTransition, I 0, B "", B noRefCbor, sumD noRefValSum, Constr 1 [], List [I 0], List [I 0]]]
      badDescDCase =
        mkYieldCaseRaw
          "rejects non-bytestring descriptor data"
          Reject
          [(ref0, dispatcherHash, descInlineDatum, redBadDescD)]
      wrongDispCase =
        mkYieldCaseRaw
          "rejects non-dispatcher input script hash"
          Reject
          [(ref0, otherDispatcherHash, descInlineDatum, redNoRef)]
   in [ yieldGroup
          ledger
          "fraud_proofs/validation_trace/ledger_output_descriptor_datum_summary_yield.main"
          [ mkDescCase "accepts no datum -> None" Accept noRefDescCbor noRefCbor (sumD noRefValSum) (Constr 1 [])
          , mkDescCase "accepts inline datum exact summary" Accept smallDatDescCbor smallDatCbor (sumD smallDatValSum) (Constr 0 [sumD smallDatSum])
          , mkDescCase "rejects no datum claimed Some" Reject noRefDescCbor noRefCbor (sumD noRefValSum) (Constr 0 [sumD wrongSum])
          , mkDescCase "rejects inline datum claimed wrong summary" Reject smallDatDescCbor smallDatCbor (sumD smallDatValSum) (Constr 0 [sumD wrongSum])
          , mkDescCase "rejects non-terminal control" Reject noRefDescCbor nonTermCbor (sumD noRefValSum) (Constr 1 [])
          , dupDispCase
          , wrongDispCase
          , badValShapeCase
          ]
      , yieldGroup
          ledger
          "fraud_proofs/validation_trace/ledger_output_descriptor_reference_script_yield.main"
          [ mkDescCase "accepts no reference script" Accept noRefDescCbor noRefCbor (sumD noRefValSum) (Constr 1 [])
          , mkDescCase "accepts Plutus V3 reference script" Accept smallRefDescCbor smallRefCbor (sumD smallRefValSum) (Constr 1 [])
          , mkDescCase "accepts Native reference script (lang 0)" Accept natRefDescCbor natRefCbor (sumD natRefValSum) (Constr 1 [])
          , mkDescCase "rejects mismatched descriptor" Reject noRefDescCbor smallRefCbor (sumD smallRefValSum) (Constr 1 [])
          , mkDescCase "rejects non-terminal control" Reject noRefDescCbor nonTermCbor (sumD noRefValSum) (Constr 1 [])
          , badDescDCase
          ]
      , yieldGroup
          ledger
          "fraud_proofs/validation_trace/ledger_output_descriptor_scan_facts_yield.main"
          [ mkDescCase "accepts protected enterprise address (noRef)" Accept noRefDescCbor noRefCborAll (sumD noRefValSum) (Constr 1 [])
          , mkDescCase "accepts inline datum output" Accept smallDatDescCbor smallDatCborAll (sumD smallDatValSum) (Constr 0 [sumD smallDatSum])
          , mkDescCase "accepts Plutus V3 ref script output" Accept smallRefDescCbor smallRefCborAll (sumD smallRefValSum) (Constr 1 [])
          , mkDescCase "accepts unprotected base address with stake cred" Accept baseDescCbor baseCborAll (sumD baseValSum) (Constr 1 [])
          , mkDescCase "rejects tampered fact 3 digest" Reject noRefDescCbor noRefCborBadF3 (sumD noRefValSum) (Constr 1 [])
          , mkDescCase "rejects missing attached facts" Reject noRefDescCbor noRefCbor (sumD noRefValSum) (Constr 1 [])
          ]
      , yieldGroup
          ledger
          "fraud_proofs/validation_trace/ledger_output_descriptor_value_summary_yield.main"
          [ mkDescCase "accepts exact value summary" Accept noRefDescCbor noRefCbor (sumD noRefValSum) (Constr 1 [])
          , mkDescCase "rejects forged value summary" Reject noRefDescCbor noRefCbor (sumD wrongSum) (Constr 1 [])
          , mkDescCase "rejects non-terminal control" Reject noRefDescCbor nonTermCbor (sumD noRefValSum) (Constr 1 [])
          ]
      ]

-- 8 Proof stage yield test groups ----------------------------------------------

stageTests :: Ledger -> [TestTree]
stageTests ledger =
  let -- maOut (len 77):
      --   0..32: a2 00 581d <29B entUnprotAddr> (33B)
      --   33..40: 01 82 1a 001e8480 a1 (8B) -> stage 2 policy_header at off 41, valSz = 7, pRem = 1
      --   41..71: 581c <28B assetPol1> a1 (31B) -> stage 3 asset at off 72, valSz = 38, aRem = 1
      --   72..76: 43 "abc" 05 (5B) -> stage 4 optional_field at off 77, valSz = 43, aCnt = 1
      maOut =
        "\xa2\x00\x58\x1d"
          <> entUnprotAddr
          <> "\x01\x82\x1a\x00\x1e\x84\x80\xa1\x58\x1c"
          <> assetPol1
          <> "\xa1\x43"
          <> "abc\x05"
      maLen = toInteger (BS.length maOut)
      (maComm, _, _) = boundedItemCommitmentM 2 0 maOut
      maCp = chunkProofAt 2 0 maOut 0
      maLeaf = assetLeafHashM assetPol1 "abc" 5
      maPeaks = peaksOfM [maLeaf]

      maScanSt1 = mkScanCtrl 1 33 2 0 entUnprotAddr 0 0 0 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      maScanSt2 = mkScanCtrl 2 41 2 0 entUnprotAddr 2000000 7 1 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      maScanSt3 = mkScanCtrl 3 72 2 0 entUnprotAddr 2000000 38 1 1 0 "" assetPol1 "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      maScanSt4 = mkScanCtrl 4 maLen 2 0 entUnprotAddr 2000000 43 0 0 0 assetPol1 "" "" 1 maPeaks (-1) 0 0 (-1) (-1) (-1) 0
      maScanTerm = mkScanCtrl 7 maLen 2 0 entUnprotAddr 2000000 43 0 0 0 assetPol1 "" "" 1 maPeaks (-1) 0 0 (-1) (-1) (-1) 0

      (_, _, maInitCbor) = mkProofCtrl 0 0 maLen maComm initialScanCtrl Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, maSt1Cbor) = mkProofCtrl 0 0 maLen maComm maScanSt1 Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, maSt2Cbor) = mkProofCtrl 0 0 maLen maComm maScanSt2 Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, maSt3Cbor) = mkProofCtrl 0 0 maLen maComm maScanSt3 Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, maSt4Cbor) = mkProofCtrl 0 0 maLen maComm maScanSt4 Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      chunkWitMa = Constr 1 [maCp, Constr 1 []]

      -- Invalid output (1 byte `0x00`) -> PInvalidOutput -> marker "\x00"
      badOut = "\x00"
      (badComm, _, _) = boundedItemCommitmentM 2 0 badOut
      badCp = chunkProofAt 2 0 badOut 0
      (_, _, badInitCbor) = mkProofCtrl 0 0 1 badComm initialScanCtrl Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing

      -- smallRefOutput (len 44): optional_field at 37 -> refScriptPayload at 41 (payRem=3) -> optional_field at 44
      srLen = toInteger (BS.length smallRefOutput)
      (srComm, _, _) = boundedItemCommitmentM 2 0 smallRefOutput
      srCp = chunkProofAt 2 0 smallRefOutput 0
      srScanOpt = mkScanCtrl 4 37 3 0 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      srScanPay = mkScanCtrl 6 41 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 3 3 38 41 3
      srScanOptEnd = mkScanCtrl 4 srLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 3 38 41 3
      srScanTerm = mkScanCtrl 7 srLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 3 38 41 3
      (_, _, srOptCbor) = mkProofCtrl 0 0 srLen srComm srScanOpt Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, srPayCbor) = mkProofCtrl 0 0 srLen srComm srScanPay Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, srOptEndCbor) = mkProofCtrl 0 0 srLen srComm srScanOptEnd Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      chunkWitSr = Constr 1 [srCp, Constr 1 []]

      -- noRefOutput (len 37): structure_finish (stage 4 end -> scan stage 7 -> LOP stage 1 value_fold)
      (_, _, noRefCbor, _, _, _) = noRefFixture
      nrLen = toInteger (BS.length noRefOutput)
      (nrComm, _, _) = boundedItemCommitmentM 2 0 noRefOutput
      nrScanOptEnd = mkScanCtrl 4 nrLen 2 0 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      nrScanTerm = mkScanCtrl 7 nrLen 2 0 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      nrValInit = mkValueCtrl 0 0 "" emptyPairSeqM emptyPairSeqM Nothing
      nrValTerm = mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just (mapSumM emptyPairSeqM))
      (_, _, nrOptEndCbor) = mkProofCtrl 0 0 nrLen nrComm nrScanOptEnd Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, nrScanTermCbor) = mkProofCtrl 0 0 nrLen nrComm nrScanTerm Nothing Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, nrValInitCbor) = mkProofCtrl 1 0 nrLen nrComm nrScanTerm (Just nrValInit) Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, nrValTermCbor) = mkProofCtrl 1 0 nrLen nrComm nrScanTerm (Just nrValTerm) Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing

      -- value_fold: (a) asset fold step on multiAssetOutput; (b) terminal -> stage 6 (noRef); (c) terminal -> stage 2 (smallDatum)
      maValInit = mkValueCtrl 0 1 "" emptyPairSeqM emptyPairSeqM Nothing
      maCurAssets1 = prependPairLocal (shortBytesSumLocal "abc") (uintSumLocal 5) emptyPairSeqM
      maValAfter1 = mkValueCtrl 0 0 assetPol1 maCurAssets1 emptyPairSeqM Nothing
      (_, _, maValStepPre) = mkProofCtrl 1 0 maLen maComm maScanTerm (Just maValInit) Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, maValStepNext) = mkProofCtrl 1 0 maLen maComm maScanTerm (Just maValAfter1) Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      valAssetWit = Constr 2 [B assetPol1, B "abc", I 5, List []]

      sdLen = toInteger (BS.length smallDatumOutput)
      (sdComm, _, _) = boundedItemCommitmentM 2 0 smallDatumOutput
      sdScanTerm = mkScanCtrl 7 sdLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] 39 3 0 (-1) (-1) (-1) 0
      sdInitDat = (I 0, List [I 1, I 0, I 39, I 3, I 0, B "", Constr 1 [], Constr 1 [], Constr 1 []])
      (_, _, sdValTermCbor) = mkProofCtrl 1 0 sdLen sdComm sdScanTerm (Just nrValTerm) Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, sdAtDatumCbor) = mkProofCtrl 2 0 sdLen sdComm sdScanTerm (Just nrValTerm) (Just sdInitDat) 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing

      -- reference_script (stage 3) on smallRefOutput
      winSrBs = BS.drop 38 smallRefOutput
      winSr = mkSpanWin 38 6 (blake256 winSrBs)
      (_, _, _, _, _, _, _, srRefPeaks) = smallRefFixture
      srHashReady = mkBlake224Ctrl 0 0 4 initChaining224 "" 0 "" 0
      (_, _, srRef0Cbor) = mkProofCtrl 3 0 srLen srComm srScanTerm (Just nrValTerm) Nothing 0 [] Nothing Nothing (Just winSr) Nothing Nothing Nothing Nothing
      (_, _, srRef1Cbor) = mkProofCtrl 3 0 srLen srComm srScanTerm (Just nrValTerm) Nothing 1 srRefPeaks Nothing Nothing (Just winSr) Nothing Nothing Nothing Nothing
      (_, _, srHashReadyCbor) = mkProofCtrl 4 0 srLen srComm srScanTerm (Just nrValTerm) Nothing 1 srRefPeaks (Just srHashReady) Nothing (Just winSr) Nothing Nothing Nothing Nothing

      -- script_hash (stage 4): (a) ready block -> round 0; (b) terminal Plutus V3 -> stage 6; (c) terminal Native -> stage 5; (d) empty native script -> PInvalidReferenceScript ("\x01")
      srHashMsg = "\x03\x6b\x6b\x6b"
      srHashRound0 =
        mkBlake224Ctrl
          1
          0
          4
          initChaining224
          (srHashMsg <> BS.replicate (128 - BS.length srHashMsg) 0)
          4
          (blake224InitWorking initChaining224 4 True)
          0
      (_, _, srHashRound0Cbor) = mkProofCtrl 4 0 srLen srComm srScanTerm (Just nrValTerm) Nothing 1 srRefPeaks (Just srHashRound0) Nothing (Just winSr) Nothing Nothing Nothing Nothing
      srHashTerm = mkBlake224Ctrl 3 4 4 (blake224FinalCV srHashMsg) "" 0 "" 0
      (_, _, srHashTermCbor) = mkProofCtrl 4 0 srLen srComm srScanTerm (Just nrValTerm) Nothing 1 srRefPeaks (Just srHashTerm) Nothing (Just winSr) Nothing Nothing Nothing Nothing
      (_, _, srTermCbor) = mkProofCtrl 6 0 srLen srComm srScanTerm (Just nrValTerm) Nothing 1 srRefPeaks (Just srHashTerm) Nothing (Just winSr) Nothing Nothing Nothing Nothing

      natLen = toInteger (BS.length nativeRefOutput)
      (natComm, _, _) = boundedItemCommitmentM 2 0 nativeRefOutput
      natCp = chunkProofAt 2 0 nativeRefOutput 0
      natScanTerm = mkScanCtrl 7 natLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 0 38 42 32
      (_, natRefPeaks, _) = boundedItemCommitmentM 2 0 (BS.drop 38 nativeRefOutput)
      natHashTerm = mkBlake224Ctrl 3 33 33 (blake224FinalCV ("\x00" <> nativeScriptPayload)) "" 0 "" 0
      natTokenCtrl = mkNativeCtrl 0 42 42 74 "" 0 0
      natFinCtrl = mkNativeCtrl 2 42 74 74 "" 0 1
      natTermCtrl = mkNativeCtrl 3 42 74 74 "" 0 1
      (_, _, natHashTermCbor) = mkProofCtrl 4 0 natLen natComm natScanTerm (Just nrValTerm) Nothing 1 natRefPeaks (Just natHashTerm) Nothing Nothing Nothing Nothing Nothing Nothing
      (_, _, natTokCbor) = mkProofCtrl 5 0 natLen natComm natScanTerm (Just nrValTerm) Nothing 1 natRefPeaks (Just natHashTerm) (Just natTokenCtrl) Nothing Nothing Nothing Nothing Nothing
      (_, _, natFinCbor) = mkProofCtrl 5 0 natLen natComm natScanTerm (Just nrValTerm) Nothing 1 natRefPeaks (Just natHashTerm) (Just natFinCtrl) Nothing Nothing Nothing Nothing Nothing
      (_, _, natTermCbor) = mkProofCtrl 5 0 natLen natComm natScanTerm (Just nrValTerm) Nothing 1 natRefPeaks (Just natHashTerm) (Just natTermCtrl) Nothing Nothing Nothing Nothing Nothing
      (_, _, natLopTermCbor) = mkProofCtrl 6 0 natLen natComm natScanTerm (Just nrValTerm) Nothing 1 natRefPeaks (Just natHashTerm) (Just natTermCtrl) Nothing Nothing Nothing Nothing Nothing

      -- Empty native script (lang 0, rLen = 0) at terminal Blake2b-224 -> PInvalidReferenceScript ("\x01")
      emptyNatOut = "\xa3\x00\x58\x1d" <> entProtAddr <> "\x01\x82\x00\xa0\x03\x82\x00\x40"
      emptyNatLen = toInteger (BS.length emptyNatOut)
      (emptyNatComm, _, _) = boundedItemCommitmentM 2 0 emptyNatOut
      (_, emptyNatPeaks, _) = boundedItemCommitmentM 2 0 (BS.drop 38 emptyNatOut)
      emptyNatScan = mkScanCtrl 7 emptyNatLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 0 38 41 0
      emptyNatHash = mkBlake224Ctrl 3 1 1 (blake224FinalCV "\x00") "" 0 "" 0
      (_, _, emptyNatHashCbor) = mkProofCtrl 4 0 emptyNatLen emptyNatComm emptyNatScan (Just nrValTerm) Nothing 1 emptyNatPeaks (Just emptyNatHash) Nothing Nothing Nothing Nothing Nothing Nothing

      -- Malformed native script (`0x00` payload) at token step -> PInvalidReferenceScript ("\x01")
      badNatOut = "\xa3\x00\x58\x1d" <> entProtAddr <> "\x01\x82\x00\xa0\x03\x82\x00\x41\x00"
      badNatLen = toInteger (BS.length badNatOut)
      (badNatComm, _, _) = boundedItemCommitmentM 2 0 badNatOut
      badNatCp = chunkProofAt 2 0 badNatOut 0
      (_, badNatPeaks, _) = boundedItemCommitmentM 2 0 (BS.drop 38 badNatOut)
      badNatScan = mkScanCtrl 7 badNatLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 0 38 41 1
      badNatHash = mkBlake224Ctrl 3 2 2 (blake224FinalCV "\x00\x00") "" 0 "" 0
      badNatTok = mkNativeCtrl 0 41 41 42 "" 0 0
      (_, _, badNatTokCbor) = mkProofCtrl 5 0 badNatLen badNatComm badNatScan (Just nrValTerm) Nothing 1 badNatPeaks (Just badNatHash) (Just badNatTok) Nothing Nothing Nothing Nothing Nothing
   in [ yieldGroup
          ledger
          "fraud_proofs/validation_trace/ledger_output_proof_structure_yield.main"
          [ mkStageCase "accepts stage 0 required_fields -> stage 1 value_header" Accept chunkWitMa maInitCbor maSt1Cbor 0
          , mkStageCase "accepts stage 1 value_header -> stage 2 policy_header" Accept chunkWitMa maSt1Cbor maSt2Cbor 0
          , mkStageCase "accepts InvalidOutput marker 0x00 on malformed CBOR" Accept (Constr 1 [badCp, Constr 1 []]) badInitCbor "\x00" 0
          , mkStageCase "rejects wrong witness (NoWitness)" Reject (Constr 0 []) maInitCbor maSt1Cbor 0
          , mkStageCase "rejects wrong role" Reject chunkWitMa maInitCbor maSt1Cbor 11
          ]
      , yieldGroup
          ledger
          "fraud_proofs/validation_trace/ledger_output_proof_value_yield.main"
          [ mkStageCase "accepts multi-asset fold step" Accept valAssetWit maValStepPre maValStepNext 1
          , mkStageCase "accepts terminal value_fold -> stage 6 (noRef)" Accept (Constr 0 []) nrValTermCbor noRefCbor 1
          , mkStageCase "accepts terminal value_fold -> stage 2 (smallDatum)" Accept (Constr 0 []) sdValTermCbor sdAtDatumCbor 1
          , mkStageCase "rejects wrong asset witness quantity" Reject (Constr 2 [B assetPol1, B "abc", I 6, List []]) maValStepPre maValStepNext 1
          , mkStageCase "rejects wrong role" Reject (Constr 0 []) nrValTermCbor noRefCbor 0
          ]
      , yieldGroup
          ledger
          "fraud_proofs/validation_trace/ledger_output_proof_reference_script_yield.main"
          [ mkStageCase "accepts chunk 0 commitment append" Accept (Constr 6 [B winSrBs]) srRef0Cbor srRef1Cbor 8
          , mkStageCase "accepts complete frontier -> stage 4 (script_hash)" Accept (Constr 0 []) srRef1Cbor srHashReadyCbor 8
          , mkStageCase "rejects mutated window bytes" Reject (Constr 6 [B "badwin"]) srRef0Cbor srRef1Cbor 8
          , mkStageCase "rejects wrong role" Reject (Constr 0 []) srRef1Cbor srHashReadyCbor 9
          ]
      , yieldGroup
          ledger
          "fraud_proofs/validation_trace/ledger_output_proof_script_hash_yield.main"
          [ mkStageCase "accepts ready block -> Blake2b-224 round 0" Accept (Constr 6 [B winSrBs]) srHashReadyCbor srHashRound0Cbor 9
          , mkStageCase "accepts terminal Plutus V3 -> stage 6" Accept (Constr 0 []) srHashTermCbor srTermCbor 9
          , mkStageCase "accepts terminal Native (lang 0) -> stage 5" Accept (Constr 0 []) natHashTermCbor natTokCbor 9
          , mkStageCase "accepts empty native script -> InvalidReferenceScript 0x01" Accept (Constr 0 []) emptyNatHashCbor "\x01" 9
          , mkStageCase "rejects wrong witness on terminal" Reject (Constr 6 [B winSrBs]) srHashTermCbor srTermCbor 9
          , mkStageCase "rejects wrong role" Reject (Constr 0 []) srHashTermCbor srTermCbor 8
          ]
      , yieldGroup
          ledger
          "fraud_proofs/validation_trace/ledger_output_proof_native_script_yield.main"
          [ mkStageCase "accepts token step on Sig native script" Accept (Constr 1 [natCp, Constr 1 []]) natTokCbor natFinCbor 10
          , mkStageCase "accepts finalize step -> native terminal" Accept (Constr 0 []) natFinCbor natTermCbor 10
          , mkStageCase "accepts native terminal -> stage 6" Accept (Constr 0 []) natTermCbor natLopTermCbor 10
          , mkStageCase "accepts malformed native script -> InvalidReferenceScript 0x01" Accept (Constr 1 [badNatCp, Constr 1 []]) badNatTokCbor "\x01" 10
          , mkStageCase "rejects wrong witness on terminal" Reject (Constr 1 [natCp, Constr 1 []]) natTermCbor natLopTermCbor 10
          , mkStageCase "rejects wrong role" Reject (Constr 0 []) natTermCbor natLopTermCbor 9
          ]
      , yieldGroup
          ledger
          "fraud_proofs/validation_trace/ledger_output_proof_structure_assets_yield.main"
          [ mkStageCase "accepts stage 2 policy_header -> stage 3 asset" Accept chunkWitMa maSt2Cbor maSt3Cbor 11
          , mkStageCase "accepts stage 3 asset -> stage 4 optional_field" Accept chunkWitMa maSt3Cbor maSt4Cbor 11
          , mkStageCase "rejects wrong stage (stage 0 required_fields)" Reject chunkWitMa maInitCbor maSt1Cbor 11
          , mkStageCase "rejects wrong role" Reject chunkWitMa maSt2Cbor maSt3Cbor 0
          ]
      , yieldGroup
          ledger
          "fraud_proofs/validation_trace/ledger_output_proof_structure_optional_yield.main"
          [ mkStageCase "accepts stage 4 optional_field (ref script header) -> stage 6 payload" Accept chunkWitSr srOptCbor srPayCbor 12
          , mkStageCase "accepts stage 6 ref script payload -> stage 4 optional_field end" Accept chunkWitSr srPayCbor srOptEndCbor 12
          , mkStageCase "rejects wrong stage (stage 0 required_fields)" Reject chunkWitMa maInitCbor maSt1Cbor 12
          , mkStageCase "rejects wrong role" Reject chunkWitSr srOptCbor srPayCbor 13
          ]
      , yieldGroup
          ledger
          "fraud_proofs/validation_trace/ledger_output_proof_structure_finish_yield.main"
          [ mkStageCase "accepts scan optional_field end -> scan stage 7" Accept (Constr 0 []) nrOptEndCbor nrScanTermCbor 13
          , mkStageCase "accepts scan stage 7 -> LOP stage 1 (value_fold)" Accept (Constr 0 []) nrScanTermCbor nrValInitCbor 13
          , mkStageCase "rejects non-NoWitness (chunk witness)" Reject chunkWitSr nrScanTermCbor nrValInitCbor 13
          , mkStageCase "rejects wrong role" Reject (Constr 0 []) nrScanTermCbor nrValInitCbor 12
          ]
      ]

-- Top-level group --------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "Ledger-output descriptor & non-datum proof yields (12 validators / 24 handlers)"
    (descriptorTests ledger <> stageTests ledger)
