{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for P077+P078 (@mint_authorization@, the 6 unported
validators beside already-landed @step_05@ in "Midgard.Validators.FaultProofs.Finalizers",
`.spend` + `.else` = 12 handlers):

* @fraud_proofs/mint_authorization/step_01.main@
* @fraud_proofs/mint_authorization/step_02.main@
* @fraud_proofs/mint_authorization/step_03.main@
* @fraud_proofs/mint_authorization/step_04.main@
* @fraud_proofs/mint_authorization/evaluate.main@
* @fraud_proofs/mint_authorization/witness_scan.main@
-}
module Validators.FaultProofs.MintAuthorization (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (be, blake, encItem, fieldOf, inlineC)
import Midgard.FaultProof.MintAuthorization.Engine (
  directionScriptAbsent,
  directionScriptUnsatisfied,
 )
import Midgard.Lib.TransitionTrace (eventToStepRootDomain, transitionTraceRootDomain)
import PlutusLedgerApi.V3 (Data (..), TxInInfo (..), TxOut (..))
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx (Tx (..), emptyTx, value)
import Validators.FaultProofs.ScriptDecodingModel (
  FrameM (..),
  boundedItemCommM,
  cborBytesM,
  cborIntM,
  cborUintM,
  frameDataExtraM,
  frameDataM,
  hashFrameM,
  plutusV3Item,
  plutusV3Payload,
  sigNativePayload,
 )
import Validators.FaultProofs.StepCases (
  bytes,
  cancelCases,
  continueCases,
  inline,
  none,
  prover,
  purposeCases,
  refAt,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture (
  BodySpec (..),
  TxFixture (..),
  acceptedBlockTx,
  acceptedContinueRed,
  acceptedChunkedBlockTx,
  baseBody,
  blake224,
  bodyOpening,
  countedRoot,
  emptyRoot,
  hash28,
  headerDataFor,
  inputAt,
  mkTxFixture,
  nextHash,
  nextOut,
  otherVkeyHash,
  outputAtAddr,
  ownScript,
  scriptAddress,
  serialise,
  singleLeafRoot,
  spend,
  step1Params,
  symbolBytes,
  terminalHash,
  threadCs,
  threadIn,
  threadNameFor,
  validSig,
  validVkey,
  validVkeyHash,
  witnessItem,
  witnessOpening,
 )

cat4 :: [Word8]
cat4 = [0x00, 0x00, 0x00, 0x17]

certPolicy :: ByteString
certPolicy = hash28 0x7d

evalHash, witScanHash :: ByteString
evalHash = hash28 0x62
witScanHash = hash28 0x63

d1Trailing :: Expect
d1Trailing =
  ShapeOnly
    "D1: unread trailing field on spend redeemer action changes no decision and reaches no output"

d1FrameExtra :: Expect
d1FrameExtra =
  ShapeOnly
    "D1: extra field on NativeScriptFrameV1 is unread; frame hash commits only the six canonical fields (Scan.hs)"

d2Sibling :: Expect
d2Sibling =
  AikenDefect
    "D2: threads of one name spent together are all satisfied by one continued output (lib/midgard/fraud-proofs/common.ak:979; PORT-STATE, Aiken defects)"

-- Shared CBOR / fixture helpers -----------------------------------------------

accusedPolicy :: ByteString
accusedPolicy = BS.replicate 28 0x42

foreignPolicy :: ByteString
foreignPolicy = hash28 0x55

nativePolicyOf :: ByteString -> ByteString
nativePolicyOf scriptBytes = blake224 (BS.cons 0 scriptBytes)

plutusV3PolicyOf :: ByteString -> ByteString
plutusV3PolicyOf scriptBytes = blake224 (BS.cons 3 scriptBytes)

sigScript :: ByteString -> ByteString
sigScript kh = "\x82\x00\x58\x1c" <> kh

afterScript :: Integer -> ByteString
afterScript slot = "\x82\x04" <> cborUintM slot

beforeScript :: Integer -> ByteString
beforeScript slot = "\x82\x05" <> cborUintM slot

mintItemCbor :: ByteString -> [(ByteString, Integer)] -> ByteString
mintItemCbor pol assets =
  "\x82\x58\x1c"
    <> pol
    <> cborMapHead (toInteger (length assets))
    <> mconcat [cborBytesM nm <> cborIntM qty | (nm, qty) <- assets]

cborMapHead :: Integer -> ByteString
cborMapHead n
  | n < 24 = BS.singleton (fromIntegral (0xa0 + n))
  | n < 256 = BS.pack [0xb8, fromIntegral n]
  | otherwise = BS.pack [0xb9, fromIntegral (n `div` 256), fromIntegral (n `mod` 256)]

cborArrayHead :: Integer -> ByteString
cborArrayHead n
  | n < 24 = BS.singleton (fromIntegral (0x80 + n))
  | n < 256 = BS.pack [0x98, fromIntegral n]
  | otherwise = BS.pack [0x99, fromIntegral (n `div` 256), fromIntegral (n `mod` 256)]

encodeFieldPreimageM :: [ByteString] -> ByteString
encodeFieldPreimageM items = cborArrayHead (toInteger (length items)) <> mconcat (fmap encItem items)

outpointKeyM :: ByteString -> Integer -> ByteString
outpointKeyM txId outIdx = "\x82\x58\x20" <> txId <> "\x19" <> be 2 outIdx

canonicalAddr :: ByteString
canonicalAddr = BS.cons 0x60 (hash28 0x11)

descriptorCborM :: Integer -> Integer -> ByteString -> ByteString -> ByteString
descriptorCborM outIdx refLang refHash refItem =
  let outComm = boundedItemCommM 2 outIdx "\xa2\x00\x40\x01\x00"
      emptyFront = blake "MidgardValidationMerkleFrontierV1\x00\x80"
      zeroRoot = bytes 32 0x00
      summary = "\x83\x58\x20" <> zeroRoot <> "\x01\x01"
      (langEnc, rHash, rTot, rComm) =
        if refLang == -1
          then ("\x20", "", 0 :: Integer, "")
          else (cborUintM refLang, refHash, toInteger (BS.length refItem), boundedItemCommM 2 outIdx refItem)
   in "\x90\x01"
        <> cborUintM outIdx
        <> cborUintM 42
        <> "\x58\x20"
        <> outComm
        <> cborBytesM canonicalAddr
        <> cborUintM 2_000_000
        <> cborUintM 0
        <> "\x58\x20"
        <> emptyFront
        <> cborUintM 5
        <> langEnc
        <> cborBytesM rHash
        <> cborUintM rTot
        <> cborBytesM rComm
        <> summary
        <> summary
        <> summary

claimHeaderAndProofs :: ByteString -> ByteString -> (Data, Data, Data)
claimHeaderAndProofs badTxId priorRoot =
  let evKey = Constr 2 [B badTxId]
      evVal = Constr 0 [I 0, Constr 2 []]
      stepVal = Constr 0 [I 1, I 0, evKey, Constr 2 [], B priorRoot, B (bytes 32 0xbb), I 0, I 0]
      evPhas = singleLeafRoot (serialise evKey) (serialise evVal)
      stepPhas = singleLeafRoot (serialise (I 0)) (serialise stepVal)
      evCounted = countedRoot eventToStepRootDomain evPhas 1
      stepCounted = countedRoot transitionTraceRootDomain stepPhas 1
      hdr =
        Constr
          0
          [ B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B emptyRoot
          , B stepCounted
          , B evCounted
          , B emptyRoot
          , I 0
          , I 0
          , I 1
          , I 0
          , I 1
          , I 1
          , I 0
          , I 1_000
          , I 2_000
          , I 1_500
          , I 0
          , I 0
          , I 0
          , I 0
          , B (hash28 0x00)
          , B (hash28 0x01)
          , I 1
          ]
      evMemb = Constr 0 [Constr eventToStepRootDomain [], B evCounted, B evPhas, I 1, evKey, evVal, List []]
      stepMemb = Constr 0 [Constr transitionTraceRootDomain [], B stepCounted, B stepPhas, I 1, I 0, stepVal, List []]
   in (hdr, evMemb, stepMemb)

chunkRefIn :: Word8 -> Integer -> ByteString -> TxInInfo
chunkRefIn tag ix bs =
  TxInInfo
    { txInInfoOutRef = refAt tag ix
    , txInInfoResolved = TxOut (scriptAddress (hash28 0x5c)) (value 2_000_000 []) (inline (B bs)) Nothing
    }

dataRefIn :: Word8 -> Integer -> Data -> TxInInfo
dataRefIn tag ix d =
  TxInInfo
    { txInInfoOutRef = refAt tag ix
    , txInInfoResolved = TxOut (scriptAddress (hash28 0x5d)) (value 2_000_000 []) (inline d) Nothing
    }

mkContTx :: ByteString -> ByteString -> Data -> Data -> [TxInInfo] -> Tx
mkContTx name destHash inState outState refs =
  emptyTx
    { inputs = [threadIn name (stepDatum (some inState))]
    , referenceInputs = refs
    , outputs = [nextOut destHash name (stepDatum (some outState))]
    , signatories = [prover]
    }

mkSiblingTx :: ByteString -> Tx -> Tx
mkSiblingTx name tx =
  let sib = (threadIn name (stepDatum none)) {txInInfoOutRef = refAt 0x5e 9}
   in tx {inputs = tx.inputs <> [sib]}

inlineItems :: [ByteString] -> Data
inlineItems = inlineC . fieldOf

spendTx :: [Data] -> String -> Expect -> Tx -> Data -> Case
spendTx = spend

reIndexDest :: ByteString -> Integer -> [Data] -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
reIndexDest dest tag tailFs tweak tx =
  let (i, o) = tweak (inputAt tx, outputAtAddr (scriptAddress dest) tx)
   in Constr 1 [Constr tag (I i : I o : tailFs)]

addTrailingField :: Data -> Data
addTrailingField = \case
  Constr 1 [Constr tag fs] -> Constr 1 [Constr tag (fs <> [I 999])]
  other -> other

step02StateD :: ByteString -> ByteString -> Integer -> Integer -> Data
step02StateD txId wsHash start end = Constr 0 [B txId, B wsHash, I start, I end]

step02ScanD :: ByteString -> ByteString -> Integer -> Integer -> ByteString -> Integer -> Integer -> ByteString -> Data -> Data
step02ScanD txId wsHash start end prior polIdx dir fHash ctrlD =
  Constr 1 [B txId, B wsHash, I start, I end, B prior, I polIdx, I dir, B fHash, ctrlD]

mintScanCtrlD :: Integer -> Integer -> Integer -> Integer -> Integer -> Maybe ByteString -> ByteString -> Bool -> Data
mintScanCtrlD cnt idx cur end remA prevOpt pol done =
  Constr
    0
    [ I cnt
    , I idx
    , I cur
    , I end
    , I remA
    , maybe none (some . B) prevOpt
    , B pol
    , Constr (if done then 1 else 0) []
    ]

step03StateD :: ByteString -> Integer -> ByteString -> ByteString -> Integer -> Integer -> ByteString -> Data
step03StateD pol dir txId wsHash start end prior =
  Constr 0 [B pol, I dir, B txId, B wsHash, I start, I end, B prior]

step04StateD :: ByteString -> ByteString -> ByteString -> Integer -> Integer -> Data
step04StateD pol txId prior fIdx cur =
  Constr 0 [B pol, B txId, B prior, I fIdx, I cur]

step05StateD :: ByteString -> Integer -> Data
step05StateD pol dir = Constr 0 [B pol, I dir]

evalStateD ::
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  [ByteString] ->
  [ByteString] ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  Data
evalStateD pol sLen rLen sStart sCnt sIdx chunkHs signerHs vStart vEnd cur nodes sRoot sDepth res =
  Constr
    0
    [ B pol
    , I sLen
    , I rLen
    , I sStart
    , I sCnt
    , I sIdx
    , List (B <$> chunkHs)
    , List (B <$> signerHs)
    , I vStart
    , I vEnd
    , I cur
    , I nodes
    , B sRoot
    , I sDepth
    , I res
    ]

witScanStateD :: ByteString -> ByteString -> ByteString -> Integer -> [ByteString] -> Integer -> Integer -> Integer -> Data
witScanStateD pol txId prior fLen chunkHs cur idx cnt =
  Constr 0 [B pol, B txId, B prior, I fLen, List (B <$> chunkHs), I cur, I idx, I cnt]

-- =============================================================================
-- 1. step_01 (params: step_02_hash, thread_policy, hub_oracle)

step01Tests :: Ledger -> TestTree
step01Tests ledger =
  testGroup
    "mint_authorization/step_01.main"
    [ differentialPort ledger "fraud_proofs/mint_authorization/step_01.main.spend" cases
    , differentialPort ledger "fraud_proofs/mint_authorization/step_01.main.else" (purposeCases ps)
    ]
  where
    ps = step1Params threadCs
    specAcc = baseBody {bStart = 10, bEnd = 20, bValidityCode = 0}
    tfAcc = mkTxFixture specAcc
    phasAcc = singleLeafRoot tfAcc.tfTxId tfAcc.tfNormalSource
    hdrAcc = headerDataFor phasAcc 1 emptyRoot 0 1_500 0 0
    nameAcc = threadNameFor cat4 hdrAcc
    outAcc = step02StateD tfAcc.tfTxId tfAcc.tfWitnessSetHash 10 20
    (txAcc, incAcc) = acceptedBlockTx cat4 hdrAcc tfAcc phasAcc none outAcc
    redAcc = Constr 1 [Constr 0 [incAcc]]

    (txChunk, incChunk) = acceptedChunkedBlockTx cat4 hdrAcc tfAcc phasAcc none outAcc
    redChunk = Constr 1 [Constr 0 [incChunk]]

    -- Honestly rejected tx (validity_code = 1)
    tfRej = mkTxFixture (specAcc {bValidityCode = 1})
    phasRej = singleLeafRoot tfRej.tfTxId tfRej.tfNormalSource
    hdrRej = headerDataFor phasRej 1 emptyRoot 0 1_500 0 0
    outRej = step02StateD tfRej.tfTxId tfRej.tfWitnessSetHash 10 20
    (txRej, incRej) = acceptedBlockTx cat4 hdrRej tfRej phasRej none outRej
    redRej = Constr 1 [Constr 0 [incRej]]

    txBadOut = txAcc {outputs = [nextOut nextHash nameAcc (stepDatum (some (step02StateD tfAcc.tfTxId tfAcc.tfWitnessSetHash 10 21)))]}
    txBadDest = txAcc {outputs = [nextOut terminalHash nameAcc (stepDatum (some outAcc))]}

    cases =
      [ spendTx ps "accepts operator-accepted native tx (phas)" Accept txAcc redAcc
      , spendTx ps "accepts operator-accepted native tx (published chunk)" Accept txChunk redChunk
      , spendTx ps "rejects honestly rejected tx (validity_code = 1)" Reject txRej redRej
      , spendTx ps "rejects wrong output state" Reject txBadOut redAcc
      , spendTx ps "rejects wrong next script hash" Reject txBadDest redAcc
      , spendTx ps "D1: trailing field on Args" d1Trailing txAcc (addTrailingField redAcc)
      , spendTx ps "D2: sibling same-name thread spent alongside" d2Sibling (mkSiblingTx nameAcc txAcc) redAcc
      ]
        <> cancelCases step1Params nameAcc none
        <> continueCases "Args" ps threadCs nameAcc txAcc (acceptedContinueRed tfAcc phasAcc (\s -> Constr 1 [s]))

-- =============================================================================
-- 2. step_02 (params: step_03_hash, thread_policy, cert_policy)

step02Tests :: Ledger -> TestTree
step02Tests ledger =
  testGroup
    "mint_authorization/step_02.main"
    [ differentialPort ledger "fraud_proofs/mint_authorization/step_02.main.spend" cases
    , differentialPort ledger "fraud_proofs/mint_authorization/step_02.main.else" (purposeCases params)
    ]
  where
    params = [B nextHash, B (symbolBytes threadCs), B certPolicy]
    priorRoot = bytes 32 0xaa

    -- Single-item mint fixture
    item0 = mintItemCbor accusedPolicy [("TOKEN", 5)]
    tf = mkTxFixture baseBody {bStart = 10, bEnd = 20, bMint = [item0]}
    (hdr, evMemb, stepMemb) = claimHeaderAndProofs tf.tfTxId priorRoot
    name = threadNameFor cat4 hdr
    inSt = step02StateD tf.tfTxId tf.tfWitnessSetHash 10 20
    outDirA = step03StateD accusedPolicy directionScriptAbsent tf.tfTxId tf.tfWitnessSetHash 10 20 priorRoot
    outDirB = step03StateD accusedPolicy directionScriptUnsatisfied tf.tfTxId tf.tfWitnessSetHash 10 20 priorRoot
    openMint = bodyOpening tf.tfCompactNormal (inlineItems [item0])

    mkArgsRed tx polIdx dir opening =
      Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr (scriptAddress nextHash) tx), hdr, evMemb, stepMemb, I polIdx, I dir, opening]]

    txDirA = mkContTx name nextHash inSt outDirA []
    redDirA = mkArgsRed txDirA 0 directionScriptAbsent openMint
    txDirB = mkContTx name nextHash inSt outDirB []
    redDirB = mkArgsRed txDirB 0 directionScriptUnsatisfied openMint

    -- PublishedArgs (InlineEvidence + StructuredEvidence via ref input)
    claimEv = Constr 0 [hdr, evMemb, stepMemb, I 0, I directionScriptAbsent]
    redPubInline = Constr 1 [Constr 1 [I (inputAt txDirA), I (outputAtAddr (scriptAddress nextHash) txDirA), Constr 0 [claimEv], openMint]]
    txPubRef = mkContTx name nextHash inSt outDirA [dataRefIn 0x60 0 claimEv]
    redPubRef =
      Constr
        1
        [ Constr
            1
            [ I (inputAt txPubRef)
            , I (outputAtAddr (scriptAddress nextHash) txPubRef)
            , Constr 1 [Constr 0 [I 0]]
            , openMint
            ]
        ]

    -- Multi-step mint scan: 34 policies, accuse policy index 33!
    -- Batch 1 (Args): processes 32 skipped items -> Scan at item_index = 32
    -- Batch 2 (AdvanceScan): processes item 32 (skip) + item 33 header + item 33 asset -> completes to step_03!
    manyItems =
      [mintItemCbor (BS.replicate 27 0x11 <> BS.singleton i) [("A", 1)] | i <- [0 .. 32 :: Word8]]
        <> [item0]
    tfMany = mkTxFixture baseBody {bStart = 10, bEnd = 20, bMint = manyItems}
    (hdrM, evMembM, stepMembM) = claimHeaderAndProofs tfMany.tfTxId priorRoot
    nameM = threadNameFor cat4 hdrM
    inStM = step02StateD tfMany.tfTxId tfMany.tfWitnessSetHash 10 20
    manyPreimage = encodeFieldPreimageM manyItems
    manyFieldHash = blake manyPreimage
    openMany = bodyOpening tfMany.tfCompactNormal (inlineItems manyItems)
    -- 34 items -> header is 2 bytes (98 22); first 32 items each have encItem len
    curAfter32 = 2 + sum (fmap (toInteger . BS.length . encItem) (take 32 manyItems))
    ctrlAfter32 = mintScanCtrlD 34 32 curAfter32 0 0 Nothing "" False
    scanSt32 = step02ScanD tfMany.tfTxId tfMany.tfWitnessSetHash 10 20 priorRoot 33 directionScriptAbsent manyFieldHash ctrlAfter32
    txBatch1 = mkContTx nameM ownScript inStM scanSt32 []
    redBatch1 =
      Constr
        1
        [ Constr
            0
            [ I (inputAt txBatch1)
            , I (outputAtAddr (scriptAddress ownScript) txBatch1)
            , hdrM
            , evMembM
            , stepMembM
            , I 33
            , I directionScriptAbsent
            , openMany
            ]
        ]
    outManyFinal = step03StateD accusedPolicy directionScriptAbsent tfMany.tfTxId tfMany.tfWitnessSetHash 10 20 priorRoot
    txBatch2 = mkContTx nameM nextHash scanSt32 outManyFinal []
    redBatch2 =
      Constr
        1
        [ Constr
            2
            [ I (inputAt txBatch2)
            , I (outputAtAddr (scriptAddress nextHash) txBatch2)
            , openMany
            ]
        ]
    txBatch2BadHash = mkContTx nameM nextHash (step02ScanD tfMany.tfTxId tfMany.tfWitnessSetHash 10 20 priorRoot 33 directionScriptAbsent (bytes 32 0xff) ctrlAfter32) outManyFinal []

    -- Negative fixtures
    badZeroItem = "\x82\x58\x1c" <> accusedPolicy <> "\xa1\x41\x41\x00"
    tfZero = mkTxFixture baseBody {bStart = 10, bEnd = 20, bMint = [badZeroItem]}
    (hdrZ, evMembZ, stepMembZ) = claimHeaderAndProofs tfZero.tfTxId priorRoot
    nameZ = threadNameFor cat4 hdrZ
    txZero = mkContTx nameZ nextHash (step02StateD tfZero.tfTxId tfZero.tfWitnessSetHash 10 20) (step03StateD accusedPolicy directionScriptAbsent tfZero.tfTxId tfZero.tfWitnessSetHash 10 20 priorRoot) []
    redZero = Constr 1 [Constr 0 [I (inputAt txZero), I (outputAtAddr (scriptAddress nextHash) txZero), hdrZ, evMembZ, stepMembZ, I 0, I directionScriptAbsent, bodyOpening tfZero.tfCompactNormal (inlineItems [badZeroItem])]]

    tfEmpty = mkTxFixture baseBody {bStart = 10, bEnd = 20, bMint = []}
    (hdrE, evMembE, stepMembE) = claimHeaderAndProofs tfEmpty.tfTxId priorRoot
    nameE = threadNameFor cat4 hdrE
    txEmpty = mkContTx nameE nextHash (step02StateD tfEmpty.tfTxId tfEmpty.tfWitnessSetHash 10 20) (step03StateD accusedPolicy directionScriptAbsent tfEmpty.tfTxId tfEmpty.tfWitnessSetHash 10 20 priorRoot) []
    redEmpty = Constr 1 [Constr 0 [I (inputAt txEmpty), I (outputAtAddr (scriptAddress nextHash) txEmpty), hdrE, evMembE, stepMembE, I 0, I directionScriptAbsent, bodyOpening tfEmpty.tfCompactNormal (inlineItems [])]]

    (otherHdr, otherEv, otherStep) = claimHeaderAndProofs tf.tfTxId (bytes 32 0xcc)
    redForeignHdr = Constr 1 [Constr 0 [I (inputAt txDirA), I (outputAtAddr (scriptAddress nextHash) txDirA), otherHdr, otherEv, otherStep, I 0, I directionScriptAbsent, openMint]]

    psFor t = [B nextHash, B (symbolBytes t), B certPolicy]
    cases =
      [ spendTx params "Args direction A reads committed policy -> step_03" Accept txDirA redDirA
      , spendTx params "Args direction B reads committed policy -> step_03" Accept txDirB redDirB
      , spendTx params "PublishedArgs inline evidence -> step_03" Accept txDirA redPubInline
      , spendTx params "PublishedArgs structured ref evidence -> step_03" Accept txPubRef redPubRef
      , spendTx params "multi-step mint scan batch 1 (Args -> Scan at 32)" Accept txBatch1 redBatch1
      , spendTx params "multi-step mint scan batch 2 (AdvanceScan -> step_03)" Accept txBatch2 redBatch2
      , spendTx params "rejects out-of-domain direction 2" Reject txDirA (mkArgsRed txDirA 0 2 openMint)
      , spendTx params "rejects substituted mint preimage" Reject txDirA (mkArgsRed txDirA 0 directionScriptAbsent (bodyOpening tf.tfCompactNormal (inlineItems [mintItemCbor foreignPolicy [("TOKEN", 5)]])))
      , spendTx params "rejects empty mint" Reject txEmpty redEmpty
      , spendTx params "rejects zero-quantity asset entry" Reject txZero redZero
      , spendTx params "rejects foreign header" Reject txDirA redForeignHdr
      , spendTx params "rejects AdvanceScan with mismatched field_hash" Reject txBatch2BadHash redBatch2
      , spendTx params "rejects Args on Scan datum" Reject txBatch2 (Constr 1 [Constr 0 [I (inputAt txBatch2), I (outputAtAddr (scriptAddress nextHash) txBatch2), hdrM, evMembM, stepMembM, I 33, I directionScriptAbsent, openMany]])
      , spendTx params "rejects AdvanceScan on State datum" Reject txDirA (Constr 1 [Constr 2 [I (inputAt txDirA), I (outputAtAddr (scriptAddress nextHash) txDirA), openMint]])
      , spendTx params "D1: trailing field on Args" d1Trailing txDirA (addTrailingField redDirA)
      , spendTx params "D1: trailing field on PublishedArgs" d1Trailing txDirA (addTrailingField redPubInline)
      , spendTx params "D1: trailing field on AdvanceScan" d1Trailing txBatch2 (addTrailingField redBatch2)
      , spendTx params "D2: sibling same-name thread spent alongside" d2Sibling (mkSiblingTx name txDirA) redDirA
      ]
        <> cancelCases psFor name (some inSt)
        <> continueCases "Args" params threadCs name txDirA (reIndexDest nextHash 0 [hdr, evMemb, stepMemb, I 0, I directionScriptAbsent, openMint])

-- =============================================================================
-- 3. step_03 (params: step_04, step_05, evaluate, witness_scan, thread_policy, cert_policy)

step03Tests :: Ledger -> TestTree
step03Tests ledger =
  testGroup
    "mint_authorization/step_03.main"
    [ differentialPort ledger "fraud_proofs/mint_authorization/step_03.main.spend" cases
    , differentialPort ledger "fraud_proofs/mint_authorization/step_03.main.else" (purposeCases params)
    ]
  where
    params = [B nextHash, B terminalHash, B evalHash, B witScanHash, B (symbolBytes threadCs), B certPolicy]
    priorRoot = bytes 32 0xaa

    -- Field 6 has one native script (sig(validVkeyHash)) and one PlutusV3 script
    inlineNativePayload = sigScript validVkeyHash
    inlineNativeItem = "\x82\x00" <> cborBytesM inlineNativePayload
    inlinePlutusItem = plutusV3Item
    field6Items = [inlineNativeItem, inlinePlutusItem]
    field7Items = [witnessItem validVkey validSig]

    tf = mkTxFixture baseBody {bStart = 10, bEnd = 20, bScriptWits = field6Items, bAddrWits = field7Items}
    name = threadNameFor cat4 (headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0)

    -- Arm 0: WitnessAbsence
    stAbs = step03StateD accusedPolicy directionScriptAbsent tf.tfTxId tf.tfWitnessSetHash 10 20 priorRoot
    out04 = step04StateD accusedPolicy tf.tfTxId priorRoot 1 0
    txAbs = mkContTx name nextHash stAbs out04 []
    openF6 items = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (inlineItems items)
    redAbs items = Constr 1 [Constr 0 [I (inputAt txAbs), I (outputAtAddr (scriptAddress nextHash) txAbs), openF6 items]]

    stAbsNativeHit = step03StateD (nativePolicyOf inlineNativePayload) directionScriptAbsent tf.tfTxId tf.tfWitnessSetHash 10 20 priorRoot
    txAbsNativeHit = mkContTx name nextHash stAbsNativeHit (step04StateD (nativePolicyOf inlineNativePayload) tf.tfTxId priorRoot 1 0) []

    stAbsPlutusHit = step03StateD (plutusV3PolicyOf plutusV3Payload) directionScriptAbsent tf.tfTxId tf.tfWitnessSetHash 10 20 priorRoot
    txAbsPlutusHit = mkContTx name nextHash stAbsPlutusHit (step04StateD (plutusV3PolicyOf plutusV3Payload) tf.tfTxId priorRoot 1 0) []

    stAbsWrongDir = step03StateD accusedPolicy directionScriptUnsatisfied tf.tfTxId tf.tfWitnessSetHash 10 20 priorRoot
    txAbsWrongDir = mkContTx name nextHash stAbsWrongDir out04 []

    -- Arm 1: EvaluateUnsatisfied
    openF7 items = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (inlineItems items)
    mkEvalCase sBytes pol dir vStart vEnd wItems =
      let st = step03StateD pol dir tf.tfTxId tf.tfWitnessSetHash vStart vEnd priorRoot
          out = step05StateD pol directionScriptUnsatisfied
          tx = mkContTx name terminalHash st out []
          red = Constr 1 [Constr 1 [I (inputAt tx), I (outputAtAddr (scriptAddress terminalHash) tx), B sBytes, openF7 wItems]]
       in (tx, red)

    unsatSig = sigScript otherVkeyHash
    satSig = sigScript validVkeyHash
    failedAll = "\x82\x01\x82" <> satSig <> unsatSig
    emptyAny = "\x82\x02\x80"
    emptyAll = "\x82\x01\x80"
    satAny = "\x82\x02\x82" <> unsatSig <> satSig
    satAtLeast = "\x83\x03\x01\x82" <> unsatSig <> satSig
    unmetAfter = afterScript 15
    metAfter = afterScript 5
    satAllBefore = "\x82\x01\x82" <> satSig <> beforeScript 30
    malformedScript = "\x82\x07\x00"

    (txEvSig, redEvSig) = mkEvalCase unsatSig (nativePolicyOf unsatSig) directionScriptUnsatisfied (-1) (-1) field7Items
    (txEvAll, redEvAll) = mkEvalCase failedAll (nativePolicyOf failedAll) directionScriptUnsatisfied (-1) (-1) field7Items
    (txEvEmptyAny, redEvEmptyAny) = mkEvalCase emptyAny (nativePolicyOf emptyAny) directionScriptUnsatisfied (-1) (-1) field7Items
    (txEvUnmetAfter, redEvUnmetAfter) = mkEvalCase unmetAfter (nativePolicyOf unmetAfter) directionScriptUnsatisfied 10 20 field7Items
    (txEvSatSig, redEvSatSig) = mkEvalCase satSig (nativePolicyOf satSig) directionScriptUnsatisfied (-1) (-1) field7Items
    (txEvSatAny, redEvSatAny) = mkEvalCase satAny (nativePolicyOf satAny) directionScriptUnsatisfied (-1) (-1) field7Items
    (txEvSatAtLeast, redEvSatAtLeast) = mkEvalCase satAtLeast (nativePolicyOf satAtLeast) directionScriptUnsatisfied (-1) (-1) field7Items
    (txEvSatAllBefore, redEvSatAllBefore) = mkEvalCase satAllBefore (nativePolicyOf satAllBefore) directionScriptUnsatisfied 10 20 field7Items
    (txEvMetAfter, redEvMetAfter) = mkEvalCase metAfter (nativePolicyOf metAfter) directionScriptUnsatisfied 10 20 field7Items
    (txEvEmptyAll, redEvEmptyAll) = mkEvalCase emptyAll (nativePolicyOf emptyAll) directionScriptUnsatisfied (-1) (-1) field7Items
    (txEvMalformed, redEvMalformed) = mkEvalCase malformedScript (nativePolicyOf malformedScript) directionScriptUnsatisfied (-1) (-1) field7Items
    (txEvWrongHash, redEvWrongHash) = mkEvalCase unsatSig accusedPolicy directionScriptUnsatisfied (-1) (-1) field7Items
    (txEvTruncF7, redEvTruncF7) = mkEvalCase unsatSig (nativePolicyOf unsatSig) directionScriptUnsatisfied (-1) (-1) []
    (txEvWrongDir, redEvWrongDir) = mkEvalCase unsatSig (nativePolicyOf unsatSig) directionScriptAbsent (-1) (-1) field7Items

    -- Arm 2: StartUnsatisfied (script_length is field 0, input_index field 1, output_index field 2!)
    f7Preimage = encodeFieldPreimageM field7Items
    rawUnsat = unsatSig <> f7Preimage
    rawP1 = BS.take 20 rawUnsat
    rawP2 = BS.drop 20 rawUnsat
    polUnsat = nativePolicyOf unsatSig
    stStartUnsat = step03StateD polUnsat directionScriptUnsatisfied tf.tfTxId tf.tfWitnessSetHash 10 20 priorRoot
    outStartUnsat1 =
      evalStateD
        polUnsat
        (toInteger (BS.length unsatSig))
        (toInteger (BS.length rawUnsat))
        (toInteger (BS.length unsatSig) + 1)
        1
        0
        [blake rawUnsat]
        []
        10
        20
        0
        0
        ""
        0
        (-1)
    txStartUnsat1 = mkContTx name evalHash stStartUnsat outStartUnsat1 [chunkRefIn 0x61 0 rawUnsat]
    redStartUnsat1 =
      Constr
        1
        [ Constr
            2
            [ I (toInteger (BS.length unsatSig))
            , I (inputAt txStartUnsat1)
            , I (outputAtAddr (scriptAddress evalHash) txStartUnsat1)
            , List [I 0]
            , openF7 field7Items
            ]
        ]
    outStartUnsat2 =
      evalStateD
        polUnsat
        (toInteger (BS.length unsatSig))
        (toInteger (BS.length rawUnsat))
        (toInteger (BS.length unsatSig) + 1)
        1
        0
        [blake rawP1, blake rawP2]
        []
        10
        20
        0
        0
        ""
        0
        (-1)
    txStartUnsat2 = mkContTx name evalHash stStartUnsat outStartUnsat2 [chunkRefIn 0x61 0 rawP1, chunkRefIn 0x61 1 rawP2]
    redStartUnsat2 =
      Constr
        1
        [ Constr
            2
            [ I (toInteger (BS.length unsatSig))
            , I (inputAt txStartUnsat2)
            , I (outputAtAddr (scriptAddress evalHash) txStartUnsat2)
            , List [I 0, I 1]
            , openF7 field7Items
            ]
        ]
    redStartUnsatZeroLen =
      Constr
        1
        [ Constr
            2
            [ I 0
            , I (inputAt txStartUnsat1)
            , I (outputAtAddr (scriptAddress evalHash) txStartUnsat1)
            , List [I 0]
            , openF7 field7Items
            ]
        ]

    -- Arm 3: StartAbsence -> witness_scan.State
    f6Preimage = encodeFieldPreimageM field6Items
    f6P1 = BS.take 10 f6Preimage
    f6P2 = BS.drop 10 f6Preimage
    outStartAbs1 = witScanStateD accusedPolicy tf.tfTxId priorRoot (toInteger (BS.length f6Preimage)) [blake f6Preimage] 1 0 2
    txStartAbs1 = mkContTx name witScanHash stAbs outStartAbs1 [chunkRefIn 0x62 0 f6Preimage]
    redStartAbs1 =
      Constr
        1
        [ Constr
            3
            [ I (inputAt txStartAbs1)
            , I (outputAtAddr (scriptAddress witScanHash) txStartAbs1)
            , List [I 0]
            , openF6 field6Items
            ]
        ]
    outStartAbs2 = witScanStateD accusedPolicy tf.tfTxId priorRoot (toInteger (BS.length f6Preimage)) [blake f6P1, blake f6P2] 1 0 2
    txStartAbs2 = mkContTx name witScanHash stAbs outStartAbs2 [chunkRefIn 0x62 0 f6P1, chunkRefIn 0x62 1 f6P2]
    redStartAbs2 =
      Constr
        1
        [ Constr
            3
            [ I (inputAt txStartAbs2)
            , I (outputAtAddr (scriptAddress witScanHash) txStartAbs2)
            , List [I 0, I 1]
            , openF6 field6Items
            ]
        ]
    txStartAbsBadChunk = mkContTx name witScanHash stAbs outStartAbs1 [chunkRefIn 0x62 0 (f6Preimage <> "\x00")]

    psFor t = [B nextHash, B terminalHash, B evalHash, B witScanHash, B (symbolBytes t), B certPolicy]
    cases =
      [ spendTx params "WitnessAbsence: clears absent inline witness -> step_04" Accept txAbs (redAbs field6Items)
      , spendTx params "WitnessAbsence: rejects matching inline native witness" Reject txAbsNativeHit (redAbs field6Items)
      , spendTx params "WitnessAbsence: rejects matching inline PlutusV3 witness" Reject txAbsPlutusHit (redAbs field6Items)
      , spendTx params "WitnessAbsence: rejects truncated field 6" Reject txAbs (redAbs [])
      , spendTx params "WitnessAbsence: rejects direction B" Reject txAbsWrongDir (redAbs field6Items)
      , spendTx params "EvaluateUnsatisfied: convicts unsigned sig -> step_05" Accept txEvSig redEvSig
      , spendTx params "EvaluateUnsatisfied: convicts failed all -> step_05" Accept txEvAll redEvAll
      , spendTx params "EvaluateUnsatisfied: convicts empty any -> step_05" Accept txEvEmptyAny redEvEmptyAny
      , spendTx params "EvaluateUnsatisfied: convicts unmet after timelock -> step_05" Accept txEvUnmetAfter redEvUnmetAfter
      , spendTx params "EvaluateUnsatisfied: rejects satisfied sig" Reject txEvSatSig redEvSatSig
      , spendTx params "EvaluateUnsatisfied: rejects satisfied any" Reject txEvSatAny redEvSatAny
      , spendTx params "EvaluateUnsatisfied: rejects satisfied at_least" Reject txEvSatAtLeast redEvSatAtLeast
      , spendTx params "EvaluateUnsatisfied: rejects satisfied all with before" Reject txEvSatAllBefore redEvSatAllBefore
      , spendTx params "EvaluateUnsatisfied: rejects met after timelock" Reject txEvMetAfter redEvMetAfter
      , spendTx params "EvaluateUnsatisfied: rejects empty all" Reject txEvEmptyAll redEvEmptyAll
      , spendTx params "EvaluateUnsatisfied: rejects malformed script payload" Reject txEvMalformed redEvMalformed
      , spendTx params "EvaluateUnsatisfied: rejects mismatched script hash" Reject txEvWrongHash redEvWrongHash
      , spendTx params "EvaluateUnsatisfied: rejects truncated field 7" Reject txEvTruncF7 redEvTruncF7
      , spendTx params "EvaluateUnsatisfied: rejects direction A" Reject txEvWrongDir redEvWrongDir
      , spendTx params "StartUnsatisfied: 1 chunk -> evaluate" Accept txStartUnsat1 redStartUnsat1
      , spendTx params "StartUnsatisfied: 2 chunks -> evaluate" Accept txStartUnsat2 redStartUnsat2
      , spendTx params "StartUnsatisfied: rejects script_length = 0" Reject txStartUnsat1 redStartUnsatZeroLen
      , spendTx params "StartAbsence: 1 chunk -> witness_scan" Accept txStartAbs1 redStartAbs1
      , spendTx params "StartAbsence: 2 chunks -> witness_scan" Accept txStartAbs2 redStartAbs2
      , spendTx params "StartAbsence: rejects tampered chunk bytes" Reject txStartAbsBadChunk redStartAbs1
      , spendTx params "D1: trailing field on WitnessAbsence" d1Trailing txAbs (addTrailingField (redAbs field6Items))
      , spendTx params "D1: trailing field on EvaluateUnsatisfied" d1Trailing txEvSig (addTrailingField redEvSig)
      , spendTx params "D1: trailing field on StartUnsatisfied" d1Trailing txStartUnsat1 (addTrailingField redStartUnsat1)
      , spendTx params "D1: trailing field on StartAbsence" d1Trailing txStartAbs1 (addTrailingField redStartAbs1)
      , spendTx params "D2: sibling same-name thread spent alongside" d2Sibling (mkSiblingTx name txAbs) (redAbs field6Items)
      ]
        <> cancelCases psFor name (some stAbs)
        <> continueCases "WitnessAbsence" params threadCs name txAbs (reIndexDest nextHash 0 [openF6 field6Items])

-- =============================================================================
-- 4. step_04 (params: step_05_hash, thread_policy, cert_policy)

step04Tests :: Ledger -> TestTree
step04Tests ledger =
  testGroup
    "mint_authorization/step_04.main"
    [ differentialPort ledger "fraud_proofs/mint_authorization/step_04.main.spend" cases
    , differentialPort ledger "fraud_proofs/mint_authorization/step_04.main.else" (purposeCases params)
    ]
  where
    params = [B terminalHash, B (symbolBytes threadCs), B certPolicy]
    spendOp = outpointKeyM (bytes 32 0x31) 0
    refOp = outpointKeyM (bytes 32 0x32) 1
    tf = mkTxFixture baseBody {bInputs = [spendOp], bRefInputs = [refOp]}
    name = threadNameFor cat4 (headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0)

    descNone = descriptorCborM 0 (-1) "" ""
    descForeign = descriptorCborM 0 0 foreignPolicy ("\x82\x00" <> cborBytesM sigNativePayload)
    descMatchV3 = descriptorCborM 0 3 accusedPolicy plutusV3Item
    descMatchNat = descriptorCborM 0 0 accusedPolicy ("\x82\x00" <> cborBytesM sigNativePayload)

    mkResolveCase fIdx cur descCbor rootVal carriedItems =
      let key = if fIdx == 1 then refOp else spendOp
          prior = singleLeafRoot key rootVal
          st = step04StateD accusedPolicy tf.tfTxId prior fIdx cur
          out = step04StateD accusedPolicy tf.tfTxId prior fIdx (cur + 1)
          tx = mkContTx name ownScript st out []
          red = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr (scriptAddress ownScript) tx), bodyOpening tf.tfCompactNormal (inlineItems carriedItems), B descCbor, List []]]
       in (tx, red)

    (txRefNone, redRefNone) = mkResolveCase 1 0 descNone descNone [refOp]
    (txRefForeign, redRefForeign) = mkResolveCase 1 0 descForeign descForeign [refOp]
    (txRefHit, redRefHit) = mkResolveCase 1 0 descMatchV3 descMatchV3 [refOp]
    (txSpendNone, redSpendNone) = mkResolveCase 0 0 descNone descNone [spendOp]
    (txSpendForeign, redSpendForeign) = mkResolveCase 0 0 descForeign descForeign [spendOp]
    (txSpendHit, redSpendHit) = mkResolveCase 0 0 descMatchNat descMatchNat [spendOp]
    (txOobCur, redOobCur) = mkResolveCase 1 1 descNone descNone [refOp]
    (txNonMember, redNonMember) = mkResolveCase 1 0 descNone descForeign [refOp]
    (txTruncRef, redTruncRef) = mkResolveCase 1 0 descNone descNone []

    priorFixed = bytes 32 0xaa
    mkCompleteCase fIdx cur carriedItems closes =
      let st = step04StateD accusedPolicy tf.tfTxId priorFixed fIdx cur
          (dest, out) =
            if closes
              then (terminalHash, step05StateD accusedPolicy directionScriptAbsent)
              else (ownScript, step04StateD accusedPolicy tf.tfTxId priorFixed 0 0)
          tx = mkContTx name dest st out []
          red = Constr 1 [Constr 1 [I (inputAt tx), I (outputAtAddr (scriptAddress dest) tx), bodyOpening tf.tfCompactNormal (inlineItems carriedItems)]]
       in (tx, red)

    (txDoneF1, redDoneF1) = mkCompleteCase 1 1 [refOp] False
    (txCloseAfterF1, redCloseAfterF1) = mkCompleteCase 1 1 [refOp] True
    (txDoneF0, redDoneF0) = mkCompleteCase 0 1 [spendOp] True
    (txEarlyF0, redEarlyF0) = mkCompleteCase 0 0 [spendOp] True
    (txEarlyF1, redEarlyF1) = mkCompleteCase 1 0 [refOp] False
    (txTruncDone, redTruncDone) = mkCompleteCase 0 0 [] True

    psFor t = [B terminalHash, B (symbolBytes t), B certPolicy]
    cases =
      [ spendTx params "ResolveNext: clears scriptless reference input" Accept txRefNone redRefNone
      , spendTx params "ResolveNext: clears foreign reference script on reference input" Accept txRefForeign redRefForeign
      , spendTx params "ResolveNext: rejects matching PlutusV3 reference script on reference input" Reject txRefHit redRefHit
      , spendTx params "ResolveNext: clears scriptless spent input" Accept txSpendNone redSpendNone
      , spendTx params "ResolveNext: clears foreign reference script on spent input" Accept txSpendForeign redSpendForeign
      , spendTx params "ResolveNext: rejects matching native script on spent input" Reject txSpendHit redSpendHit
      , spendTx params "ResolveNext: rejects out-of-range cursor" Reject txOobCur redOobCur
      , spendTx params "ResolveNext: rejects non-member descriptor" Reject txNonMember redNonMember
      , spendTx params "ResolveNext: rejects truncated field-1 preimage" Reject txTruncRef redTruncRef
      , spendTx params "AdvanceComplete: field 1 -> field 0 cursor 0" Accept txDoneF1 redDoneF1
      , spendTx params "AdvanceComplete: rejects closing after field 1" Reject txCloseAfterF1 redCloseAfterF1
      , spendTx params "AdvanceComplete: field 0 complete -> step_05" Accept txDoneF0 redDoneF0
      , spendTx params "AdvanceComplete: rejects early completion on field 0" Reject txEarlyF0 redEarlyF0
      , spendTx params "AdvanceComplete: rejects early completion on field 1" Reject txEarlyF1 redEarlyF1
      , spendTx params "AdvanceComplete: rejects truncated preimage" Reject txTruncDone redTruncDone
      , spendTx params "D1: trailing field on ResolveNext" d1Trailing txRefNone (addTrailingField redRefNone)
      , spendTx params "D1: trailing field on AdvanceComplete" d1Trailing txDoneF0 (addTrailingField redDoneF0)
      , spendTx params "D2: sibling same-name thread spent alongside" d2Sibling (mkSiblingTx name txDoneF0) redDoneF0
      ]
        <> cancelCases psFor name (some (step04StateD accusedPolicy tf.tfTxId priorFixed 0 1))
        <> continueCases "AdvanceComplete" params threadCs name txDoneF0 (reIndexDest terminalHash 1 [bodyOpening tf.tfCompactNormal (inlineItems [spendOp])])

-- =============================================================================
-- 5. evaluate (params: step_05_hash, thread_policy)

evaluateTests :: Ledger -> TestTree
evaluateTests ledger =
  testGroup
    "mint_authorization/evaluate.main"
    [ differentialPort ledger "fraud_proofs/mint_authorization/evaluate.main.spend" cases
    , differentialPort ledger "fraud_proofs/mint_authorization/evaluate.main.else" (purposeCases params)
    ]
  where
    params = [B terminalHash, B (symbolBytes threadCs)]
    name = threadNameFor cat4 (headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0)

    -- Nested `any([any([])])` = 82 02 81 82 02 80 -> Token, Token, Frame -> result = 0
    nestedAny = "\x82\x02\x81\x82\x02\x80"
    polNested = nativePolicyOf nestedAny
    parentFrame = FrameM "" 2 1 1 0 0
    stNested0 = evalStateD polNested 6 6 0 0 0 [blake nestedAny] [] (-1) (-1) 0 0 "" 0 (-1)
    stNestedDone = evalStateD polNested 6 6 0 0 0 [blake nestedAny] [] (-1) (-1) 6 2 "" 0 0
    txNested = mkContTx name ownScript stNested0 stNestedDone [chunkRefIn 0x63 0 nestedAny]
    redNested = Constr 1 [Constr 0 [I (inputAt txNested), I (outputAtAddr (scriptAddress ownScript) txNested), List [I 0], List [Constr 0 [], Constr 0 [], Constr 1 [frameDataM parentFrame]]]]
    redNestedExtraFrame = Constr 1 [Constr 0 [I (inputAt txNested), I (outputAtAddr (scriptAddress ownScript) txNested), List [I 0], List [Constr 0 [], Constr 0 [], Constr 1 [frameDataExtraM parentFrame]]]]
    redNestedForgedFrame = Constr 1 [Constr 0 [I (inputAt txNested), I (outputAtAddr (scriptAddress ownScript) txNested), List [I 0], List [Constr 0 [], Constr 0 [], Constr 1 [frameDataM (parentFrame {fmKind = 1})]]]]
    redNestedEmptyOps = Constr 1 [Constr 0 [I (inputAt txNested), I (outputAtAddr (scriptAddress ownScript) txNested), List [I 0], List []]]

    -- Signer + Token over 2 chunks (sig(otherVkeyHash) with validVkey signed -> result = 0)
    unsatSig = sigScript otherVkeyHash
    f7Pre = encodeFieldPreimageM [witnessItem validVkey validSig]
    rawSig = unsatSig <> f7Pre
    rawS1 = BS.take 40 rawSig
    rawS2 = BS.drop 40 rawSig
    polSig = nativePolicyOf unsatSig
    sLen = toInteger (BS.length unsatSig)
    rLen = toInteger (BS.length rawSig)
    stSig0 = evalStateD polSig sLen rLen (sLen + 1) 1 0 [blake rawS1, blake rawS2] [] (-1) (-1) 0 0 "" 0 (-1)
    stSigDone = evalStateD polSig sLen rLen (sLen + 1) 1 1 [blake rawS1, blake rawS2] [validVkeyHash] (-1) (-1) sLen 1 "" 0 0
    txSig2 = mkContTx name ownScript stSig0 stSigDone [chunkRefIn 0x64 0 rawS1, chunkRefIn 0x64 1 rawS2]
    redSig2 = Constr 1 [Constr 0 [I (inputAt txSig2), I (outputAtAddr (scriptAddress ownScript) txSig2), List [I 0, I 1], List [Constr 2 [], Constr 0 []]]]
    redSigReordered = Constr 1 [Constr 0 [I (inputAt txSig2), I (outputAtAddr (scriptAddress ownScript) txSig2), List [I 1, I 0], List [Constr 2 [], Constr 0 []]]]
    redSigEarlyTok = Constr 1 [Constr 0 [I (inputAt txSig2), I (outputAtAddr (scriptAddress ownScript) txSig2), List [I 0, I 1], List [Constr 0 []]]]
    redSigTooMany = Constr 1 [Constr 0 [I (inputAt txSig2), I (outputAtAddr (scriptAddress ownScript) txSig2), List [I 0, I 1], List [Constr 2 [], Constr 2 []]]]

    -- Satisfied sig -> result = 1 (accepted by Advance, rejected by Finalize)
    satSig = sigScript validVkeyHash
    rawSat = satSig <> f7Pre
    polSat = nativePolicyOf satSig
    stSat0 = evalStateD polSat sLen rLen (sLen + 1) 1 0 [blake rawSat] [] (-1) (-1) 0 0 "" 0 (-1)
    stSatDone = evalStateD polSat sLen rLen (sLen + 1) 1 1 [blake rawSat] [validVkeyHash] (-1) (-1) sLen 1 "" 0 1
    txSat = mkContTx name ownScript stSat0 stSatDone [chunkRefIn 0x65 0 rawSat]
    redSat = Constr 1 [Constr 0 [I (inputAt txSat), I (outputAtAddr (scriptAddress ownScript) txSat), List [I 0], List [Constr 2 [], Constr 0 []]]]

    -- Finalize
    out05 = step05StateD polNested directionScriptUnsatisfied
    txFin = mkContTx name terminalHash stNestedDone out05 []
    redFin = Constr 1 [Constr 1 [I (inputAt txFin), I (outputAtAddr (scriptAddress terminalHash) txFin)]]
    txFinSat = mkContTx name terminalHash stSatDone (step05StateD polSat directionScriptUnsatisfied) []
    txFinEarlyCur = mkContTx name terminalHash (evalStateD polNested 6 6 0 0 0 [blake nestedAny] [] (-1) (-1) 5 2 "" 0 0) out05 []
    txFinNonEmptyStack = mkContTx name terminalHash (evalStateD polNested 6 6 0 0 0 [blake nestedAny] [] (-1) (-1) 6 2 (hashFrameM parentFrame) 1 0) out05 []

    psFor t = [B terminalHash, B (symbolBytes t)]
    cases =
      [ spendTx params "Advance: nested [Token, Token, Frame] -> result = 0" Accept txNested redNested
      , spendTx params "Advance: 2-chunk [Signer, Token] unsigned sig -> result = 0" Accept txSig2 redSig2
      , spendTx params "Advance: [Signer, Token] signed sig -> result = 1" Accept txSat redSat
      , spendTx params "Advance: rejects forged parent frame hash" Reject txNested redNestedForgedFrame
      , spendTx params "Advance: rejects empty operations list" Reject txNested redNestedEmptyOps
      , spendTx params "Advance: rejects reordered chunks" Reject txSig2 redSigReordered
      , spendTx params "Advance: rejects Token before signer collection finishes" Reject txSig2 redSigEarlyTok
      , spendTx params "Advance: rejects Signer past signer_count" Reject txSig2 redSigTooMany
      , spendTx params "Finalize: result = 0 at terminal -> step_05" Accept txFin redFin
      , spendTx params "Finalize: rejects satisfied result = 1" Reject txFinSat redFin
      , spendTx params "Finalize: rejects incomplete cursor" Reject txFinEarlyCur redFin
      , spendTx params "Finalize: rejects non-empty stack" Reject txFinNonEmptyStack redFin
      , spendTx params "D1: extra field on NativeScriptFrameV1 in Frame op" d1FrameExtra txNested redNestedExtraFrame
      , spendTx params "D1: trailing field on Advance" d1Trailing txNested (addTrailingField redNested)
      , spendTx params "D1: trailing field on Finalize" d1Trailing txFin (addTrailingField redFin)
      , spendTx params "D2: sibling same-name thread spent alongside" d2Sibling (mkSiblingTx name txFin) redFin
      ]
        <> cancelCases psFor name (some stNestedDone)
        <> continueCases "Finalize" params threadCs name txFin (reIndexDest terminalHash 1 [])

-- =============================================================================
-- 6. witness_scan (params: step_04_hash, thread_policy)

witnessScanTests :: Ledger -> TestTree
witnessScanTests ledger =
  testGroup
    "mint_authorization/witness_scan.main"
    [ differentialPort ledger "fraud_proofs/mint_authorization/witness_scan.main.spend" cases
    , differentialPort ledger "fraud_proofs/mint_authorization/witness_scan.main.else" (purposeCases params)
    ]
  where
    params = [B nextHash, B (symbolBytes threadCs)]
    priorRoot = bytes 32 0xaa
    badTxId = bytes 32 0x77
    name = threadNameFor cat4 (headerDataFor emptyRoot 0 emptyRoot 0 1_500 0 0)

    -- 2 non-matching witnesses (PlutusV3 + Native) across 2 chunks
    natItem = "\x82\x00" <> cborBytesM sigNativePayload
    items2 = [plutusV3Item, natItem]
    pre2 = encodeFieldPreimageM items2
    p1 = BS.take 12 pre2
    p2 = BS.drop 12 pre2
    len2 = toInteger (BS.length pre2)

    st0 = witScanStateD accusedPolicy badTxId priorRoot len2 [blake p1, blake p2] 1 0 2
    stDone = witScanStateD accusedPolicy badTxId priorRoot len2 [blake p1, blake p2] len2 2 2
    txAdv = mkContTx name ownScript st0 stDone [chunkRefIn 0x66 0 p1, chunkRefIn 0x66 1 p2]
    redAdv = Constr 1 [Constr 0 [I (inputAt txAdv), I (outputAtAddr (scriptAddress ownScript) txAdv), List [I 0, I 1]]]

    -- Batch boundary: 18 items -> first Advance processes 16, second processes remaining 2
    items18 = replicate 18 plutusV3Item
    pre18 = encodeFieldPreimageM items18
    len18 = toInteger (BS.length pre18)
    cur16 = 1 + 16 * toInteger (BS.length (encItem plutusV3Item))
    st18_0 = witScanStateD accusedPolicy badTxId priorRoot len18 [blake pre18] 1 0 18
    st18_16 = witScanStateD accusedPolicy badTxId priorRoot len18 [blake pre18] cur16 16 18
    st18_18 = witScanStateD accusedPolicy badTxId priorRoot len18 [blake pre18] len18 18 18
    txB1 = mkContTx name ownScript st18_0 st18_16 [chunkRefIn 0x67 0 pre18]
    redB1 = Constr 1 [Constr 0 [I (inputAt txB1), I (outputAtAddr (scriptAddress ownScript) txB1), List [I 0]]]
    txB2 = mkContTx name ownScript st18_16 st18_18 [chunkRefIn 0x67 0 pre18]
    redB2 = Constr 1 [Constr 0 [I (inputAt txB2), I (outputAtAddr (scriptAddress ownScript) txB2), List [I 0]]]

    -- Rejects: matching PlutusV3 witness, non-minimal item envelope, tampered chunk, item_index == item_count
    plutPol = plutusV3PolicyOf plutusV3Payload
    stMatch = witScanStateD plutPol badTxId priorRoot len2 [blake p1, blake p2] 1 0 2
    txMatch = mkContTx name ownScript stMatch (witScanStateD plutPol badTxId priorRoot len2 [blake p1, blake p2] len2 2 2) [chunkRefIn 0x66 0 p1, chunkRefIn 0x66 1 p2]

    nonMinPre = "\x81\x58\x03\x82\x03\x40"
    stNonMin = witScanStateD accusedPolicy badTxId priorRoot 6 [blake nonMinPre] 1 0 1
    txNonMin = mkContTx name ownScript stNonMin (witScanStateD accusedPolicy badTxId priorRoot 6 [blake nonMinPre] 6 1 1) [chunkRefIn 0x68 0 nonMinPre]
    redNonMin = Constr 1 [Constr 0 [I (inputAt txNonMin), I (outputAtAddr (scriptAddress ownScript) txNonMin), List [I 0]]]

    txTampered = mkContTx name ownScript st0 stDone [chunkRefIn 0x66 0 (p1 <> "\x00"), chunkRefIn 0x66 1 p2]
    txAlreadyDone = mkContTx name ownScript stDone stDone [chunkRefIn 0x66 0 p1, chunkRefIn 0x66 1 p2]

    -- Finalize
    out04 = step04StateD accusedPolicy badTxId priorRoot 1 0
    txFin = mkContTx name nextHash stDone out04 []
    redFin = Constr 1 [Constr 1 [I (inputAt txFin), I (outputAtAddr (scriptAddress nextHash) txFin)]]
    txFinEarlyIdx = mkContTx name nextHash st0 out04 []
    txFinUnderCur = mkContTx name nextHash (witScanStateD accusedPolicy badTxId priorRoot len2 [blake p1, blake p2] (len2 - 1) 2 2) out04 []

    psFor t = [B nextHash, B (symbolBytes t)]
    cases =
      [ spendTx params "Advance: 2-chunk absent witnesses -> cursor at end" Accept txAdv redAdv
      , spendTx params "Advance: 18-item batch 1 -> item_index 16" Accept txB1 redB1
      , spendTx params "Advance: 18-item batch 2 -> item_index 18" Accept txB2 redB2
      , spendTx params "Advance: rejects matching witness policy hash" Reject txMatch redAdv
      , spendTx params "Advance: rejects non-minimal item envelope" Reject txNonMin redNonMin
      , spendTx params "Advance: rejects tampered chunk" Reject txTampered redAdv
      , spendTx params "Advance: rejects when item_index == item_count" Reject txAlreadyDone redAdv
      , spendTx params "Finalize: cursor == field_length & idx == count -> step_04" Accept txFin redFin
      , spendTx params "Finalize: rejects item_index < item_count" Reject txFinEarlyIdx redFin
      , spendTx params "Finalize: rejects cursor < field_length (understated count)" Reject txFinUnderCur redFin
      , spendTx params "D1: trailing field on Advance" d1Trailing txAdv (addTrailingField redAdv)
      , spendTx params "D1: trailing field on Finalize" d1Trailing txFin (addTrailingField redFin)
      , spendTx params "D2: sibling same-name thread spent alongside" d2Sibling (mkSiblingTx name txFin) redFin
      ]
        <> cancelCases psFor name (some stDone)
        <> continueCases "Finalize" params threadCs name txFin (reIndexDest nextHash 1 [])

-- =============================================================================
-- Top-level suite

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "mint_authorization (P077+P078: 6 validators / 12 handlers)"
    [ step01Tests ledger
    , step02Tests ledger
    , step03Tests ledger
    , step04Tests ledger
    , evaluateTests ledger
    , witnessScanTests ledger
    ]
