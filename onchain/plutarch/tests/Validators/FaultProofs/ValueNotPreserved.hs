{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for P068+P069 (@value_not_preserved@, all 16
unported validators / 32 handlers `.spend` + `.else` beside @step_04@ in
"Validators.FaultProofs.Finalizers"):

Classic steps (3):
* @fraud_proofs/value_not_preserved/step_01.main@
* @fraud_proofs/value_not_preserved/step_02.main@
* @fraud_proofs/value_not_preserved/step_03.main@

Union validators (13):
* @fraud_proofs/value_not_preserved/union_accepted_source.main@
* @fraud_proofs/value_not_preserved/union_forced_source.main@
* @fraud_proofs/value_not_preserved/union_event.main@
* @fraud_proofs/value_not_preserved/union_pre_state.main@
* @fraud_proofs/value_not_preserved/union_inputs.main@
* @fraud_proofs/value_not_preserved/union_input_value.main@
* @fraud_proofs/value_not_preserved/union_assets.main@
* @fraud_proofs/value_not_preserved/union_field_grammar.main@
* @fraud_proofs/value_not_preserved/union_outputs.main@
* @fraud_proofs/value_not_preserved/union_output_scan.main@
* @fraud_proofs/value_not_preserved/union_mint.main@
* @fraud_proofs/value_not_preserved/union_update.main@
* @fraud_proofs/value_not_preserved/union_terminal.main@
-}
module Validators.FaultProofs.ValueNotPreserved (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Word (Word8)
import Kernels.LoProof1Model (
  assetLeafHashM,
  cborBytes,
  cborUint,
  frontierCommitmentM,
  initialScanCtrl,
  peaksOfM,
 )
import Kernels.NativeTxSupport (
  arrayHeader,
  be,
  blake,
  encItem,
  fieldOf,
  grammarCheckpoint,
  grammarDigest,
  inlineC,
  rawIn,
  walkCheckpoint,
  walkDigest,
 )
import PlutusLedgerApi.V3 (
  Data (..),
  ScriptPurpose (..),
  TxInInfo (..),
  toData,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Expect (..), Ledger, differentialPort, evaluated, preprodScripts)
import Testing.Tx (Tx (..), emptyTx, spendingContext)
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  none,
  ownRef,
  prover,
  purposeCases,
  refAt,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture (
  BodySpec (..),
  TxFixture (..),
  acceptedBlockTx,
  baseBody,
  blockRef,
  bodyOpening,
  countedRoot,
  emptyRoot,
  finalizeBaseTx,
  finalizeChecks,
  forcedLeaf,
  forcedMembership,
  fpPolicy,
  hash28,
  headerDataFor,
  hubHash,
  hubRef,
  inputAt,
  mkTxFixture,
  nextHash,
  nextOut,
  outputAtAddr,
  ownScript,
  redeemerAt,
  refAtIdx,
  scriptAddress,
  serialise,
  singleLeafRoot,
  spend,
  symbolBytes,
  threadCs,
  threadIn,
  threadNameFor,
  witnessOpening,
 )

-- Shared identities & expectations --------------------------------------------

cat4 :: [Word8]
cat4 = [0x00, 0x00, 0x00, 0x19]

step02Hash, step03Hash, step04Hash :: ByteString
step02Hash = nextHash
step03Hash = hash28 0x62
step04Hash = hash28 0x63

accSrcHash, forSrcHash, eventHash, preStateHash, inputsHash, inputValHash :: ByteString
accSrcHash = hash28 0x64
forSrcHash = hash28 0x65
eventHash = hash28 0x66
preStateHash = hash28 0x67
inputsHash = hash28 0x68
inputValHash = hash28 0x69

assetsHash, grammarHash, outputsHash, outScanHash, mintHash, updateHash, terminalHash :: ByteString
assetsHash = hash28 0x6a
grammarHash = hash28 0x6b
outputsHash = hash28 0x6c
outScanHash = hash28 0x6d
mintHash = hash28 0x6e
updateHash = hash28 0x6f
terminalHash = hash28 0x70

d1Trailing :: Expect
d1Trailing =
  ShapeOnly
    "D1: unread trailing field on spend redeemer action changes no decision and reaches no output"

d2Sibling :: Expect
d2Sibling =
  AikenDefect
    "D2: threads of one name spent together are all satisfied by one continued output (lib/midgard/fraud-proofs/common.ak:979; PORT-STATE, Aiken defects)"

addTrailing :: Data -> Data
addTrailing = \case
  Constr 1 [Constr tag fs] -> Constr 1 [Constr tag (fs <> [I 999])]
  other -> other

mkSiblingTx :: ByteString -> Tx -> Tx
mkSiblingTx tName tx =
  let sib = (threadIn tName (stepDatum none)) {txInInfoOutRef = refAt 0x5e 9}
   in tx {inputs = tx.inputs <> [sib]}

stepTx :: ByteString -> [TxInInfo] -> Data -> ByteString -> Data -> Tx
stepTx tName refs inSt destHash outSt =
  emptyTx
    { inputs = [threadIn tName (stepDatum (some inSt))]
    , referenceInputs = refs
    , outputs = [nextOut destHash tName (stepDatum (some outSt))]
    , signatories = [prover]
    }

reIndex :: ByteString -> Integer -> [Data] -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
reIndex dest tag tailFs tweak tx =
  let (i, o) = tweak (inputAt tx, outputAtAddr (scriptAddress dest) tx)
   in Constr 1 [Constr tag (I i : I o : tailFs)]

-- Independent wire builders ---------------------------------------------------

adaAssetD :: Data
adaAssetD = Constr 0 []

tokenAssetD :: ByteString -> ByteString -> Data
tokenAssetD pol nm = Constr 1 [B pol, B nm]

dirInflatedD, dirDeflatedD :: Data
dirInflatedD = Constr 0 []
dirDeflatedD = Constr 1 []

claimAccD :: Data -> Data -> Data
claimAccD asset dir = Constr 0 [asset, dir]

claimForcedD :: Data
claimForcedD = Constr 1 []

claimForcedAccD :: Data -> Data -> Data
claimForcedAccD asset dir = Constr 2 [asset, dir]

polA, polB :: ByteString
polA = hash28 0xa1
polB = hash28 0xb2

nmA, nmB :: ByteString
nmA = "TOK_A"
nmB = "TOK_B"

tokAD :: Data
tokAD = tokenAssetD polA nmA

-- | Canonical `MidgardTxInput` CBOR (`82 58 20 <txid> 19 <be2 idx>`).
inputCborM :: ByteString -> Integer -> ByteString
inputCborM tid ix = "\x82\x58\x20" <> tid <> "\x19" <> be 2 ix

-- | Canonical `MidgardTxInput` Plutus Data.
inputDataM :: ByteString -> Integer -> Data
inputDataM tid ix = Constr 0 [B tid, I ix]

-- | Canonical CBOR signed integer matching `cbor.serialise(n)` for small |n|.
cborIntM :: Integer -> ByteString
cborIntM n
  | n >= 0 = cborUint n
  | n >= -24 = BS.singleton (fromInteger (0x20 + (-1 - n)))
  | n >= -256 = BS.pack [0x38, fromInteger (-1 - n)]
  | otherwise = error "cborIntM: range"

-- | Canonical field-2 output item CBOR with optional native assets (sorted).
outputCborM :: ByteString -> Integer -> [(ByteString, [(ByteString, Integer)])] -> ByteString
outputCborM addr coin policies =
  "\xa2\x00"
    <> cborBytes addr
    <> "\x01\x82"
    <> cborUint coin
    <> mapHead (length policies)
    <> mconcat
      [ "\x58\x1c"
          <> p
          <> mapHead (length assets)
          <> mconcat [cborBytes nm <> cborUint qty | (nm, qty) <- assets]
      | (p, assets) <- policies
      ]
  where
    mapHead k
      | k < 24 = BS.singleton (fromIntegral (0xa0 + k))
      | otherwise = error "mapHead"

-- | Canonical field-5 mint policy item CBOR: `[policy_id(28), {name: qty, ...}]`.
mintItemCborM :: ByteString -> [(ByteString, Integer)] -> ByteString
mintItemCborM pol assets =
  "\x82\x58\x1c"
    <> pol
    <> BS.singleton (fromIntegral (0xa0 + length assets))
    <> mconcat [cborBytes nm <> cborIntM qty | (nm, qty) <- assets]

-- | Canonical `LedgerOutputCommitmentV1` descriptor CBOR.
descriptorCborM :: Integer -> ByteString -> Integer -> [(ByteString, ByteString, Integer)] -> ByteString
descriptorCborM outIdx addr coin assets =
  let rA = bytes 32 0x44
      summary = "\x83\x58\x20" <> rA <> "\x01\x01"
      leaves = [assetLeafHashM p nm q | (p, nm, q) <- assets]
      cnt = toInteger (length leaves)
      fComm = frontierCommitmentM cnt (peaksOfM leaves)
   in "\x90\x01"
        <> cborUint outIdx
        <> cborUint 60
        <> "\x58\x20"
        <> rA
        <> cborBytes addr
        <> cborUint coin
        <> cborUint cnt
        <> "\x58\x20"
        <> fComm
        <> "\x05\x20\x40\x00\x40"
        <> summary
        <> summary
        <> summary

peakData :: (Integer, ByteString) -> Data
peakData (h, d) = Constr 0 [I h, B d]

walkCpAt :: ByteString -> Integer -> [ByteString] -> Int -> ByteString
walkCpAt tid fi items idx =
  let raw = fieldOf items
      hdrLen = toInteger (BS.length (arrayHeader (length items)))
      offs = scanl (\acc it -> acc + toInteger (BS.length (encItem it))) hdrLen items
   in walkCheckpoint tid fi (toInteger (BS.length raw)) (toInteger (length items)) (toInteger idx) (offs !! idx)

gramCpAt :: ByteString -> Integer -> [ByteString] -> Int -> ByteString
gramCpAt tid fi items idx =
  let raw = fieldOf items
      hdrLen = toInteger (BS.length (arrayHeader (length items)))
      offs = scanl (\acc it -> acc + toInteger (BS.length (encItem it))) hdrLen items
   in grammarCheckpoint tid fi (blake raw) (toInteger (BS.length raw)) (toInteger (length items)) (toInteger idx) (offs !! idx)

entAddr :: ByteString
entAddr = "\x60" <> hash28 0x44

-- | Build HeaderV1 with custom prev_utxos_root, transition_trace_root, event_to_step_root, counts.
headerWithRoots :: ByteString -> ByteString -> Integer -> ByteString -> Integer -> ByteString -> ByteString -> Integer -> Integer -> Data
headerWithRoots prevUtxos txPhas txCnt forPhas forCnt traceRoot eventRoot evCnt trCnt =
  case headerDataFor txPhas txCnt forPhas forCnt 100 0 0 of
    Constr 0 fs ->
      let upd i v xs = take i xs <> [v] <> drop (i + 1) xs
          fs' =
            upd 0 (B prevUtxos)
              . upd 6 (B traceRoot)
              . upd 7 (B eventRoot)
              . upd 13 (I evCnt)
              . upd 14 (I trCnt)
              $ fs
       in Constr 0 fs'
    other -> other

balanceD :: ByteString -> Data -> ByteString -> Integer -> ByteString -> Data
balanceD tid claim preRoot loveDelta assetRoot =
  Constr 0 [B tid, claim, B preRoot, I loveDelta, B assetRoot]

-- | @mpf.root(mpf.empty)@ = 32 zero bytes (@union.empty_delta_root()@).
nullRoot :: ByteString
nullRoot = BS.replicate 32 0

foldStateD :: Data -> Data -> Data
foldStateD bal cont = Constr 0 [bal, cont]

-- =============================================================================
-- 1. step_01.main

step01Tests :: Ledger -> TestTree
step01Tests ledger =
  testGroup
    "value_not_preserved/step_01.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/step_01.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/step_01.main.else" (purposeCases params)
    ]
  where
    psFor t = [B step02Hash, B (symbolBytes t), B hubHash, B accSrcHash, B forSrcHash]
    params = psFor threadCs

    tfAcc = mkTxFixture baseBody {bFee = 250_000, bValidityCode = 0}
    tfRej = mkTxFixture baseBody {bFee = 250_000, bValidityCode = 1}
    prevRoot = bytes 32 0xaa

    txPhasAcc = singleLeafRoot tfAcc.tfTxId tfAcc.tfNormalSource
    txPhasRej = singleLeafRoot tfRej.tfTxId tfRej.tfNormalSource
    hdrAcc = headerWithRoots prevRoot txPhasAcc 1 emptyRoot 0 emptyRoot emptyRoot 1 1
    hdrRej = headerWithRoots prevRoot txPhasRej 1 emptyRoot 0 emptyRoot emptyRoot 1 1

    mkStep2St tf asset dir = Constr 0 [B tf.tfTxId, asset, dir, I tf.tfSpec.bFee, B prevRoot, I 0, I 0]

    (txTok, inclTok) = acceptedBlockTx cat4 hdrAcc tfAcc txPhasAcc none (mkStep2St tfAcc tokAD dirInflatedD)
    redTok = case inclTok of
      Constr 0 [txIncl] -> Constr 1 [Constr 0 [txIncl, tokAD, dirInflatedD]]
      _ -> error "unexpected"

    (txAda, inclAda) = acceptedBlockTx cat4 hdrAcc tfAcc txPhasAcc none (mkStep2St tfAcc adaAssetD dirDeflatedD)
    redAda = case inclAda of
      Constr 0 [txIncl] -> Constr 1 [Constr 0 [txIncl, adaAssetD, dirDeflatedD]]
      _ -> error "unexpected"

    (txRejCode, inclRej) = acceptedBlockTx cat4 hdrRej tfRej txPhasRej none (mkStep2St tfRej tokAD dirInflatedD)
    redRejCode = case inclRej of
      Constr 0 [txIncl] -> Constr 1 [Constr 0 [txIncl, tokAD, dirInflatedD]]
      _ -> error "unexpected"

    badTokD = tokenAssetD (bytes 27 0xaa) nmA
    (txBadPol, inclBadPol) = acceptedBlockTx cat4 hdrAcc tfAcc txPhasAcc none (mkStep2St tfAcc badTokD dirInflatedD)
    redBadPol = case inclBadPol of
      Constr 0 [txIncl] -> Constr 1 [Constr 0 [txIncl, badTokD, dirInflatedD]]
      _ -> error "unexpected"

    -- LaunchUnion arm (Constr 1)
    tName = threadNameFor cat4 hdrAcc
    cAccTok = claimAccD tokAD dirInflatedD
    txLaunchAcc =
      emptyTx
        { inputs = [threadIn tName (stepDatum none)]
        , outputs = [nextOut accSrcHash tName (stepDatum (some cAccTok))]
        , signatories = [prover]
        }
    redLaunchAcc = Constr 1 [Constr 1 [I 0, I 0, cAccTok]]

    txLaunchFor =
      emptyTx
        { inputs = [threadIn tName (stepDatum none)]
        , outputs = [nextOut forSrcHash tName (stepDatum (some claimForcedD))]
        , signatories = [prover]
        }
    redLaunchFor = Constr 1 [Constr 1 [I 0, I 0, claimForcedD]]

    txLaunchWrongDest = txLaunchFor {outputs = [nextOut accSrcHash tName (stepDatum (some claimForcedD))]}
    txLaunchHasState = txLaunchFor {inputs = [threadIn tName (stepDatum (some claimForcedD))]}
    cBadTok = claimAccD badTokD dirInflatedD
    txLaunchBadAsset =
      emptyTx
        { inputs = [threadIn tName (stepDatum none)]
        , outputs = [nextOut accSrcHash tName (stepDatum (some cBadTok))]
        , signatories = [prover]
        }
    redLaunchBadAsset = Constr 1 [Constr 1 [I 0, I 0, cBadTok]]

    -- ForcedAcceptedImbalance (Constr 2 [asset, dir]) -> forSrcHash
    cForAccAda = claimForcedAccD adaAssetD dirInflatedD
    cForAccTok = claimForcedAccD tokAD dirDeflatedD
    txLaunchForAccAda =
      emptyTx
        { inputs = [threadIn tName (stepDatum none)]
        , outputs = [nextOut forSrcHash tName (stepDatum (some cForAccAda))]
        , signatories = [prover]
        }
    redLaunchForAccAda = Constr 1 [Constr 1 [I 0, I 0, cForAccAda]]
    txLaunchForAccTok =
      emptyTx
        { inputs = [threadIn tName (stepDatum none)]
        , outputs = [nextOut forSrcHash tName (stepDatum (some cForAccTok))]
        , signatories = [prover]
        }
    redLaunchForAccTok = Constr 1 [Constr 1 [I 0, I 0, cForAccTok]]
    txLaunchForAccWrongDest = txLaunchForAccAda {outputs = [nextOut accSrcHash tName (stepDatum (some cForAccAda))]}
    cForAccBadTok = claimForcedAccD badTokD dirInflatedD
    txLaunchForAccBadTok =
      emptyTx
        { inputs = [threadIn tName (stepDatum none)]
        , outputs = [nextOut forSrcHash tName (stepDatum (some cForAccBadTok))]
        , signatories = [prover]
        }
    redLaunchForAccBadTok = Constr 1 [Constr 1 [I 0, I 0, cForAccBadTok]]
    cForAccBadDir = claimForcedAccD adaAssetD (Constr 2 [])
    txLaunchForAccBadDir =
      emptyTx
        { inputs = [threadIn tName (stepDatum none)]
        , outputs = [nextOut forSrcHash tName (stepDatum (some cForAccBadDir))]
        , signatories = [prover]
        }
    redLaunchForAccBadDir = Constr 1 [Constr 1 [I 0, I 0, cForAccBadDir]]

    cases =
      [ spend params "Args: accepted tx + token claim -> step_02" Accept txTok redTok
      , spend params "Args: accepted tx + ADA claim -> step_02" Accept txAda redAda
      , spend params "Args: rejects validity_code != 0" Reject txRejCode redRejCode
      , spend params "Args: rejects 27-byte policy id" Reject txBadPol redBadPol
      , spend params "LaunchUnion: AcceptedImbalance -> union_accepted_source" Accept txLaunchAcc redLaunchAcc
      , spend params "LaunchUnion: ForcedConservation -> union_forced_source" Accept txLaunchFor redLaunchFor
      , spend params "LaunchUnion: ForcedAcceptedImbalance ADA -> union_forced_source" Accept txLaunchForAccAda redLaunchForAccAda
      , spend params "LaunchUnion: ForcedAcceptedImbalance Token -> union_forced_source" Accept txLaunchForAccTok redLaunchForAccTok
      , spend params "LaunchUnion: rejects ForcedAcceptedImbalance to accepted_source" Reject txLaunchForAccWrongDest redLaunchForAccAda
      , spend params "LaunchUnion: rejects ForcedAcceptedImbalance malformed token policy" Reject txLaunchForAccBadTok redLaunchForAccBadTok
      , spend params "LaunchUnion: rejects ForcedAcceptedImbalance invalid direction tag" Reject txLaunchForAccBadDir redLaunchForAccBadDir
      , spend params "LaunchUnion: rejects ForcedConservation to accepted_source" Reject txLaunchWrongDest redLaunchFor
      , spend params "LaunchUnion: rejects non-None input state" Reject txLaunchHasState redLaunchFor
      , spend params "LaunchUnion: rejects malformed token policy" Reject txLaunchBadAsset redLaunchBadAsset
      , spend params "D1: trailing field on Args" d1Trailing txTok (addTrailing redTok)
      , spend params "D1: trailing field on LaunchUnion" d1Trailing txLaunchFor (addTrailing redLaunchFor)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txLaunchFor) redLaunchFor
      ]
        <> cancelCases psFor tName none
        <> continueCases "LaunchUnion" params threadCs tName txLaunchFor (reIndex forSrcHash 1 [claimForcedD])

-- =============================================================================
-- 2. step_02.main

step02Tests :: Ledger -> TestTree
step02Tests ledger =
  testGroup
    "value_not_preserved/step_02.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/step_02.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/step_02.main.else" (purposeCases params)
    ]
  where
    psFor t = [B step03Hash, B (symbolBytes t), B fpPolicy]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x02

    inp0 = inputCborM (bytes 32 0x11) 0
    tf = mkTxFixture baseBody {bInputs = [inp0]}

    -- Descriptor with 2 asset leaves (polA/nmA=40, polB/nmB=15)
    leaf0 = assetLeafHashM polA nmA 40
    leaf1 = assetLeafHashM polB nmB 15
    peaks2 = peaksOfM [leaf0, leaf1]
    descTok = descriptorCborM 0 entAddr 10_000_000 [(polA, nmA, 40), (polB, nmB, 15)]
    descAda = descriptorCborM 0 entAddr 10_000_000 []
    rootTok = singleLeafRoot inp0 descTok
    rootAda = singleLeafRoot inp0 descAda

    stTok0 = Constr 0 [B tf.tfTxId, tokAD, dirInflatedD, I 200_000, B rootTok, I 0, I 0]
    stTok1 = Constr 0 [B tf.tfTxId, tokAD, dirInflatedD, I 200_000, B rootTok, I 1, I 40]
    stAda0 = Constr 0 [B tf.tfTxId, adaAssetD, dirInflatedD, I 200_000, B rootAda, I 0, I 0]
    stAda1 = Constr 0 [B tf.tfTxId, adaAssetD, dirInflatedD, I 200_000, B rootAda, I 1, I 10_000_000]
    stStep3 = Constr 0 [B tf.tfTxId, tokAD, dirInflatedD, I 200_000, I 40]

    opBody = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 0))
    opWit = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (inlineC (tf.tfFields !! 0))

    opLeaf0 = Constr 0 [B polA, B nmA, I 40, List [B leaf1]]
    opLeaf1 = Constr 0 [B polB, B nmB, I 15, List [B leaf0]]
    witTok = Constr 0 [B descTok, List [], List (peakData <$> peaks2), List [opLeaf0, opLeaf1]]
    witAda = Constr 0 [B descAda, List [], List [], List []]
    witAdaNonEmptyPeaks = Constr 0 [B descAda, List [], List (peakData <$> peaks2), List []]
    witTrunc = Constr 0 [B descTok, List [], List (peakData <$> peaks2), List [opLeaf0]]
    witForgedQty = Constr 0 [B descTok, List [], List (peakData <$> peaks2), List [Constr 0 [B polA, B nmA, I 400, List [B leaf1]], opLeaf1]]
    witForgedDesc = Constr 0 [B descAda, List [], List (peakData <$> peaks2), List [opLeaf0, opLeaf1]]

    txFoldTok = stepTx tName [] stTok0 ownScript stTok1
    redFoldTok = Constr 1 [Constr 0 [Constr 0 [I 0, I 0, opBody, witTok]]]
    txFoldAda = stepTx tName [] stAda0 ownScript stAda1
    redFoldAda = Constr 1 [Constr 0 [Constr 0 [I 0, I 0, opBody, witAda]]]
    redFoldWitOp = Constr 1 [Constr 0 [Constr 0 [I 0, I 0, opWit, witTok]]]
    redFoldAdaExtra = Constr 1 [Constr 0 [Constr 0 [I 0, I 0, opBody, witAdaNonEmptyPeaks]]]
    redFoldTrunc = Constr 1 [Constr 0 [Constr 0 [I 0, I 0, opBody, witTrunc]]]
    redFoldBadQty = Constr 1 [Constr 0 [Constr 0 [I 0, I 0, opBody, witForgedQty]]]
    redFoldBadDesc = Constr 1 [Constr 0 [Constr 0 [I 0, I 0, opBody, witForgedDesc]]]

    txFin = stepTx tName [] stTok1 step03Hash stStep3
    redFin = Constr 1 [Constr 1 [I 0, I 0, opBody]]
    txFinEarly = stepTx tName [] stTok0 step03Hash (Constr 0 [B tf.tfTxId, tokAD, dirInflatedD, I 200_000, I 0])

    cases =
      [ spend params "FoldInput: token 2-leaf descriptor -> +40" Accept txFoldTok redFoldTok
      , spend params "FoldInput: ADA descriptor -> +10_000_000" Accept txFoldAda redFoldAda
      , spend params "FoldInput: rejects witness opening" Reject txFoldTok redFoldWitOp
      , spend params "FoldInput: rejects non-empty peaks on ADA claim" Reject txFoldAda redFoldAdaExtra
      , spend params "FoldInput: rejects truncated asset openings" Reject txFoldTok redFoldTrunc
      , spend params "FoldInput: rejects forged leaf quantity" Reject txFoldTok redFoldBadQty
      , spend params "FoldInput: rejects forged descriptor bytes" Reject txFoldTok redFoldBadDesc
      , spend params "FinishInputs: cursor == count -> step_03" Accept txFin redFin
      , spend params "FinishInputs: rejects premature finish (cursor 0 < 1)" Reject txFinEarly redFin
      , spend params "D1: trailing field on FinishInputs" d1Trailing txFin (addTrailing redFin)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txFin) redFin
      ]
        <> cancelCases psFor tName (some stTok0)
        <> continueCases "FinishInputs" params threadCs tName txFin (reIndex step03Hash 1 [opBody])

-- =============================================================================
-- 3. step_03.main

step03Tests :: Ledger -> TestTree
step03Tests ledger =
  testGroup
    "value_not_preserved/step_03.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/step_03.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/step_03.main.else" (purposeCases params)
    ]
  where
    psFor t = [B step04Hash, B (symbolBytes t), B fpPolicy]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x03

    outTok = outputCborM entAddr 5_000_000 [(polA, [(nmA, 50)])]
    mintTok = mintItemCborM polA [(nmA, 25)]
    tfTok = mkTxFixture baseBody {bOutputs = [outTok], bMint = [mintTok], bFee = 1_000_000}

    outAda = outputCborM entAddr 9_500_000 []
    tfAda = mkTxFixture baseBody {bOutputs = [outAda], bMint = [], bFee = 1_000_000}

    -- Token: 40 inflow - 50 outflow + 25 mint = +15
    stInTok = Constr 0 [B tfTok.tfTxId, tokAD, dirDeflatedD, I 1_000_000, I 40]
    stOutTok = Constr 0 [B tfTok.tfTxId, tokAD, dirDeflatedD, I 15]
    cOutTok = inlineC (tfTok.tfFields !! 2)
    cMintTok = inlineC (tfTok.tfFields !! 5)
    txTok = stepTx tName [] stInTok step04Hash stOutTok
    redTok = Constr 1 [Constr 0 [I 0, I 0, B tfTok.tfCompactNormal, cOutTok, some cMintTok]]
    redTokNoMint = Constr 1 [Constr 0 [I 0, I 0, B tfTok.tfCompactNormal, cOutTok, none]]

    -- ADA: 10_000_000 - 9_500_000 - 1_000_000 = -500_000
    stInAda = Constr 0 [B tfAda.tfTxId, adaAssetD, dirInflatedD, I 1_000_000, I 10_000_000]
    stOutAda = Constr 0 [B tfAda.tfTxId, adaAssetD, dirInflatedD, I (-500_000)]
    cOutAda = inlineC (tfAda.tfFields !! 2)
    cMintAda = inlineC (tfAda.tfFields !! 5)
    txAda = stepTx tName [] stInAda step04Hash stOutAda
    redAda = Constr 1 [Constr 0 [I 0, I 0, B tfAda.tfCompactNormal, cOutAda, none]]
    redAdaWithMint = Constr 1 [Constr 0 [I 0, I 0, B tfAda.tfCompactNormal, cOutAda, some cMintAda]]
    redAdaBadOut = Constr 1 [Constr 0 [I 0, I 0, B tfAda.tfCompactNormal, cOutTok, none]]

    cases =
      [ spend params "token fold: 40 - 50 + 25 = 15 -> step_04" Accept txTok redTok
      , spend params "ADA fold: 10M - 9.5M - 1M = -500k -> step_04" Accept txAda redAda
      , spend params "token: rejects missing mint carriage" Reject txTok redTokNoMint
      , spend params "ADA: rejects Some mint carriage" Reject txAda redAdaWithMint
      , spend params "rejects substituted outputs preimage" Reject txAda redAdaBadOut
      , spend params "D1: trailing field on Args" d1Trailing txAda (addTrailing redAda)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txAda) redAda
      ]
        <> cancelCases psFor tName (some stInAda)
        <> continueCases "Args" params threadCs tName txAda (reIndex step04Hash 0 [B tfAda.tfCompactNormal, cOutAda, none])

-- =============================================================================
-- 4. union_accepted_source.main

unionAcceptedSourceTests :: Ledger -> TestTree
unionAcceptedSourceTests ledger =
  testGroup
    "value_not_preserved/union_accepted_source.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_accepted_source.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_accepted_source.main.else" (purposeCases params)
    ]
  where
    psFor t = [B nextHash, B (symbolBytes t), B hubHash]
    params = psFor threadCs

    tf = mkTxFixture baseBody {bFee = 300_000, bValidityCode = 0}
    tfRej = mkTxFixture baseBody {bFee = 300_000, bValidityCode = 1}
    txPhas = singleLeafRoot tf.tfTxId tf.tfNormalSource
    txPhasRej = singleLeafRoot tfRej.tfTxId tfRej.tfNormalSource
    trRoot = bytes 32 0xc1
    evRoot = bytes 32 0xc2
    hdr = headerWithRoots emptyRoot txPhas 1 emptyRoot 0 trRoot evRoot 2 2
    hdrRej = headerWithRoots emptyRoot txPhasRej 1 emptyRoot 0 trRoot evRoot 2 2

    claimOk = claimAccD tokAD dirInflatedD
    outSt = Constr 0 [B tf.tfTxId, claimOk, I 300_000, Constr 2 [B tf.tfTxId], B evRoot, I 2, B trRoot, I 2]
    (txOk, inclOk) = acceptedBlockTx cat4 hdr tf txPhas (some claimOk) outSt
    redOk = Constr 1 [inclOk]

    (txRej, inclRej) = acceptedBlockTx cat4 hdrRej tfRej txPhasRej (some claimOk) outSt
    redRej = Constr 1 [inclRej]

    (txForcedClaim, inclFC) = acceptedBlockTx cat4 hdr tf txPhas (some claimForcedD) outSt
    redFC = Constr 1 [inclFC]

    tName = threadNameFor cat4 hdr

    reIndexAcc tweak tx =
      let (i, o) = tweak (inputAt tx, outputAtAddr (scriptAddress nextHash) tx)
       in Constr
            1
            [ Constr
                0
                [ Constr
                    0
                    [ I i
                    , I o
                    , I (refAtIdx tx hubRef)
                    , I (refAtIdx tx blockRef)
                    , B tf.tfTxId
                    , B tf.tfNormalSource
                    , B txPhas
                    , List []
                    ]
                ]
            ]

    cases =
      [ spend params "AcceptedImbalance + accepted tx -> SourceState" Accept txOk redOk
      , spend params "rejects validity_code != 0" Reject txRej redRej
      , spend params "rejects ForcedConservation input claim" Reject txForcedClaim redFC
      , spend params "D1: trailing field on RedeemerCarriedInclusion" d1Trailing txOk (addTrailing redOk)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txOk) redOk
      ]
        <> cancelCases psFor tName (some claimOk)
        <> continueCases "RedeemerCarriedInclusion" params threadCs tName txOk reIndexAcc

-- =============================================================================
-- 5. union_forced_source.main

unionForcedSourceTests :: Ledger -> TestTree
unionForcedSourceTests ledger =
  testGroup
    "value_not_preserved/union_forced_source.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_forced_source.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_forced_source.main.else" (purposeCases params)
    ]
  where
    psFor t = [B eventHash, B (symbolBytes t)]
    params = psFor threadCs

    tf = mkTxFixture baseBody {bFee = 330_000}
    orderKey = toData (refAt 0x22 0)
    leafVnp = forcedLeaf tf (Just (Constr 46 []))
    leafOther = forcedLeaf tf (Just (Constr 39 []))
    leafValid = forcedLeaf tf Nothing
    (fRootVnp, memVnp) = forcedMembership orderKey leafVnp
    (fRootOther, memOther) = forcedMembership orderKey leafOther
    (fRootValid, memValid) = forcedMembership orderKey leafValid

    trRoot = bytes 32 0xd1
    evRoot = bytes 32 0xd2
    hdrVnp = headerWithRoots emptyRoot emptyRoot 0 fRootVnp 1 trRoot evRoot 1 1
    hdrOther = headerWithRoots emptyRoot emptyRoot 0 fRootOther 1 trRoot evRoot 1 1
    hdrValid = headerWithRoots emptyRoot emptyRoot 0 fRootValid 1 trRoot evRoot 1 1
    tNameVnp = threadNameFor cat4 hdrVnp
    tNameOther = threadNameFor cat4 hdrOther
    tNameValid = threadNameFor cat4 hdrValid

    outSt = Constr 0 [B tf.tfTxId, claimForcedD, I 330_000, Constr 1 [orderKey], B evRoot, I 1, B trRoot, I 1]
    txOk = stepTx tNameVnp [] claimForcedD eventHash outSt
    redOk = Constr 1 [Constr 0 [I 0, I 0, hdrVnp, memVnp]]

    txBadReason = stepTx tNameOther [] claimForcedD eventHash outSt
    redBadReason = Constr 1 [Constr 0 [I 0, I 0, hdrOther, memOther]]

    txWrongClaim = stepTx tNameVnp [] (claimAccD adaAssetD dirInflatedD) eventHash outSt
    txWrongThread = stepTx (BS.pack cat4 <> bytes 28 0xff) [] claimForcedD eventHash outSt

    -- P0-1: ForcedAcceptedImbalance (tag 2) + ForcedTxValid (Direction A)
    cForAccAda = claimForcedAccD adaAssetD dirInflatedD
    outStForAcc = Constr 0 [B tf.tfTxId, cForAccAda, I 330_000, Constr 1 [orderKey], B evRoot, I 1, B trRoot, I 1]
    txForAccOk = stepTx tNameValid [] cForAccAda eventHash outStForAcc
    redForAccOk = Constr 1 [Constr 0 [I 0, I 0, hdrValid, memValid]]
    txForAccOnRejected = stepTx tNameVnp [] cForAccAda eventHash outStForAcc
    txForConsOnValid = stepTx tNameValid [] claimForcedD eventHash outSt
    cForAccBadPol = claimForcedAccD (tokenAssetD (bytes 27 0xaa) nmA) dirInflatedD
    outStForAccBadPol = Constr 0 [B tf.tfTxId, cForAccBadPol, I 330_000, Constr 1 [orderKey], B evRoot, I 1, B trRoot, I 1]
    txForAccBadPol = stepTx tNameValid [] cForAccBadPol eventHash outStForAccBadPol

    cases =
      [ spend params "ForcedConservation + ValueNotPreserved (46) -> SourceState" Accept txOk redOk
      , spend params "ForcedAcceptedImbalance + ForcedTxValid -> SourceState" Accept txForAccOk redForAccOk
      , spend params "rejects ForcedAcceptedImbalance on ForcedTxInvalid (46)" Reject txForAccOnRejected redOk
      , spend params "rejects ForcedConservation on ForcedTxValid" Reject txForConsOnValid redForAccOk
      , spend params "rejects ForcedAcceptedImbalance with malformed token policy" Reject txForAccBadPol redForAccOk
      , spend params "rejects non-ValueNotPreserved reason (39)" Reject txBadReason redBadReason
      , spend params "rejects AcceptedImbalance claim" Reject txWrongClaim redOk
      , spend params "rejects header hash mismatch with thread name" Reject txWrongThread redOk
      , spend params "D1: trailing field on Args" d1Trailing txOk (addTrailing redOk)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tNameVnp txOk) redOk
      ]
        <> cancelCases psFor tNameVnp (some claimForcedD)
        <> continueCases "Args" params threadCs tNameVnp txOk (reIndex eventHash 0 [hdrVnp, memVnp])

-- =============================================================================
-- 6. union_event.main

unionEventTests :: Ledger -> TestTree
unionEventTests ledger =
  testGroup
    "value_not_preserved/union_event.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_event.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_event.main.else" (purposeCases params)
    ]
  where
    psFor t = [B preStateHash, B (symbolBytes t)]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x06

    tid = bytes 32 0x11
    ekL2 = Constr 2 [B tid]
    valL2 = Constr 0 [I 0, Constr 2 []] -- step_index=0, L2Transaction
    evPhas = singleLeafRoot (serialise ekL2) (serialise valL2)
    evRoot = countedRoot 5 evPhas 1
    trRoot = bytes 32 0x99
    memL2 = Constr 0 [Constr 5 [], B evRoot, B evPhas, I 1, ekL2, valL2, List []]

    stIn = Constr 0 [B tid, claimForcedD, I 200_000, ekL2, B evRoot, I 1, B trRoot, I 1]
    stOut = Constr 0 [B tid, claimForcedD, I 200_000, ekL2, B trRoot, I 1, I 0]

    valBadPhase = Constr 0 [I 0, Constr 1 []] -- ForcedTransaction for L2 key
    evPhasBP = singleLeafRoot (serialise ekL2) (serialise valBadPhase)
    evRootBP = countedRoot 5 evPhasBP 1
    memBP = Constr 0 [Constr 5 [], B evRootBP, B evPhasBP, I 1, ekL2, valBadPhase, List []]
    stInBP = Constr 0 [B tid, claimForcedD, I 200_000, ekL2, B evRootBP, I 1, B trRoot, I 1]

    valOob = Constr 0 [I 1, Constr 2 []] -- step_index 1 >= trace_count 1
    evPhasOob = singleLeafRoot (serialise ekL2) (serialise valOob)
    evRootOob = countedRoot 5 evPhasOob 1
    memOob = Constr 0 [Constr 5 [], B evRootOob, B evPhasOob, I 1, ekL2, valOob, List []]
    stInOob = Constr 0 [B tid, claimForcedD, I 200_000, ekL2, B evRootOob, I 1, B trRoot, I 1]
    stOutOob = Constr 0 [B tid, claimForcedD, I 200_000, ekL2, B trRoot, I 1, I 1]

    txOk = stepTx tName [] stIn preStateHash stOut
    redOk = Constr 1 [Constr 0 [I 0, I 0, memL2]]
    txBP = stepTx tName [] stInBP preStateHash stOut
    redBP = Constr 1 [Constr 0 [I 0, I 0, memBP]]
    txOob = stepTx tName [] stInOob preStateHash stOutOob
    redOob = Constr 1 [Constr 0 [I 0, I 0, memOob]]

    cases =
      [ spend params "L2TransactionEventKey -> EventState" Accept txOk redOk
      , spend params "rejects mismatched phase" Reject txBP redBP
      , spend params "rejects step_index >= trace_count" Reject txOob redOob
      , spend params "D1: trailing field on Args" d1Trailing txOk (addTrailing redOk)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txOk) redOk
      ]
        <> cancelCases psFor tName (some stIn)
        <> continueCases "Args" params threadCs tName txOk (reIndex preStateHash 0 [memL2])

-- =============================================================================
-- 7. union_pre_state.main

unionPreStateTests :: Ledger -> TestTree
unionPreStateTests ledger =
  testGroup
    "value_not_preserved/union_pre_state.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_pre_state.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_pre_state.main.else" (purposeCases params)
    ]
  where
    psFor t = [B inputsHash, B (symbolBytes t)]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x07

    tid = bytes 32 0x12
    ek = Constr 2 [B tid]
    preUtxos = bytes 32 0xaa
    postUtxos = bytes 32 0xbb
    mkStep ver si phaseTag = Constr 0 [I ver, I si, ek, Constr phaseTag [], B preUtxos, B postUtxos, I 0, I 200_000]
    trStep = mkStep 1 0 2
    trPhas = singleLeafRoot (serialise (I 0)) (serialise trStep)
    trRoot = countedRoot 4 trPhas 1
    memOk = Constr 0 [Constr 4 [], B trRoot, B trPhas, I 1, I 0, trStep, List []]

    stIn = Constr 0 [B tid, claimForcedD, I 200_000, ek, B trRoot, I 1, I 0]
    stOut = foldStateD (balanceD tid claimForcedD preUtxos (-200_000) nullRoot) (Constr 0 [I 0])

    trBadVer = mkStep 2 0 2
    trPhasBV = singleLeafRoot (serialise (I 0)) (serialise trBadVer)
    trRootBV = countedRoot 4 trPhasBV 1
    memBV = Constr 0 [Constr 4 [], B trRootBV, B trPhasBV, I 1, I 0, trBadVer, List []]
    stInBV = Constr 0 [B tid, claimForcedD, I 200_000, ek, B trRootBV, I 1, I 0]

    txOk = stepTx tName [] stIn inputsHash stOut
    redOk = Constr 1 [Constr 0 [I 0, I 0, memOk]]
    txBV = stepTx tName [] stInBV inputsHash stOut
    redBV = Constr 1 [Constr 0 [I 0, I 0, memBV]]

    cases =
      [ spend params "authenticated pre-state -> FoldState(lovelace = -fee, Inputs 0)" Accept txOk redOk
      , spend params "rejects schema_version != 1" Reject txBV redBV
      , spend params "D1: trailing field on Args" d1Trailing txOk (addTrailing redOk)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txOk) redOk
      ]
        <> cancelCases psFor tName (some stIn)
        <> continueCases "Args" params threadCs tName txOk (reIndex inputsHash 0 [memOk])

-- =============================================================================
-- 8. union_inputs.main

unionInputsTests :: Ledger -> TestTree
unionInputsTests ledger =
  testGroup
    "value_not_preserved/union_inputs.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_inputs.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_inputs.main.else" (purposeCases params)
    ]
  where
    psFor t = [B inputValHash, B grammarHash, B fpPolicy, B (symbolBytes t)]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x08

    iTxId = bytes 32 0x11
    inp0 = inputCborM iTxId 0
    tf = mkTxFixture baseBody {bInputs = [inp0]}

    balAcc = balanceD tf.tfTxId (claimAccD tokAD dirInflatedD) emptyRoot (-200_000) emptyRoot
    balFor = balanceD tf.tfTxId claimForcedD emptyRoot (-200_000) emptyRoot
    balForAcc = balanceD tf.tfTxId (claimForcedAccD adaAssetD dirInflatedD) emptyRoot (-200_000) emptyRoot

    opAcc = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 0))
    opFor = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 0))

    stCur0 = foldStateD balAcc (Constr 0 [I 0])
    stSel0 = foldStateD balAcc (Constr 0 [inputDataM iTxId 0, I 0, B ownScript])
    stCur1 = foldStateD balAcc (Constr 0 [I 1])
    stGram2 = foldStateD balAcc (Constr 0 [I 2, none])
    stCur2 = foldStateD balAcc (Constr 0 [I 2])

    stFor0 = foldStateD balFor (Constr 0 [I 0])
    stForSel0 = foldStateD balFor (Constr 0 [inputDataM iTxId 0, I 0, B ownScript])
    stForAcc0 = foldStateD balForAcc (Constr 0 [I 0])
    stForAccSel0 = foldStateD balForAcc (Constr 0 [inputDataM iTxId 0, I 0, B ownScript])

    txSel = stepTx tName [] stCur0 inputValHash stSel0
    redAcc = Constr 1 [Constr 0 [I 0, I 0, opAcc]]
    txDone = stepTx tName [] stCur1 grammarHash stGram2
    txOob = stepTx tName [] stCur2 grammarHash stGram2
    txForSel = stepTx tName [] stFor0 inputValHash stForSel0
    txForAccSel = stepTx tName [] stForAcc0 inputValHash stForAccSel0
    redFor = Constr 1 [Constr 0 [I 0, I 0, opFor]]

    cases =
      [ spend params "cursor < count (Accepted) -> SelectedInput" Accept txSel redAcc
      , spend params "cursor == count -> FieldGrammar(2, None)" Accept txDone redAcc
      , spend params "cursor < count (Forced source_kind=1) -> SelectedInput" Accept txForSel redFor
      , spend params "cursor < count (ForcedAcceptedImbalance source_kind=1) -> SelectedInput" Accept txForAccSel redFor
      , spend params "rejects cursor > count" Reject txOob redAcc
      , spend params "rejects normal compact on ForcedConservation" Reject txForSel redAcc
      , spend params "rejects normal compact on ForcedAcceptedImbalance" Reject txForAccSel redAcc
      , spend params "D1: trailing field on Args" d1Trailing txSel (addTrailing redAcc)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txSel) redAcc
      ]
        <> cancelCases psFor tName (some stCur0)
        <> continueCases "Args" params threadCs tName txSel (reIndex inputValHash 0 [opAcc])

-- =============================================================================
-- 9. union_input_value.main

unionInputValueTests :: Ledger -> TestTree
unionInputValueTests ledger =
  testGroup
    "value_not_preserved/union_input_value.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_input_value.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_input_value.main.else" (purposeCases params)
    ]
  where
    psFor t = [B assetsHash, B (symbolBytes t)]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x09

    iTxId = bytes 32 0x11
    inpKey = inputCborM iTxId 0
    leaf0 = assetLeafHashM polA nmA 40
    fComm = frontierCommitmentM 1 (peaksOfM [leaf0])
    desc = descriptorCborM 0 entAddr 5_000_000 [(polA, nmA, 40)]
    preRoot = singleLeafRoot inpKey desc

    balIn = balanceD (bytes 32 0x22) claimForcedD preRoot (-200_000) emptyRoot
    balOut = balanceD (bytes 32 0x22) claimForcedD preRoot 4_800_000 emptyRoot
    stIn = foldStateD balIn (Constr 0 [inputDataM iTxId 0, I 0, B inputsHash])
    stOut = foldStateD balOut (Constr 0 [I 1, B fComm, I 0, I 1, B inputsHash, Constr 0 [I 1]])

    txOk = stepTx tName [] stIn assetsHash stOut
    redOk = Constr 1 [Constr 0 [I 0, I 0, B desc, List []]]
    redBadDesc = Constr 1 [Constr 0 [I 0, I 0, B (desc <> "\x00"), List []]]

    cases =
      [ spend params "authenticates descriptor -> AssetCursor(sign=+1) & +lovelace" Accept txOk redOk
      , spend params "rejects tampered descriptor bytes" Reject txOk redBadDesc
      , spend params "D1: trailing field on Args" d1Trailing txOk (addTrailing redOk)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txOk) redOk
      ]
        <> cancelCases psFor tName (some stIn)
        <> continueCases "Args" params threadCs tName txOk (reIndex assetsHash 0 [B desc, List []])

-- =============================================================================
-- 10. union_assets.main

unionAssetsTests :: Ledger -> TestTree
unionAssetsTests ledger =
  testGroup
    "value_not_preserved/union_assets.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_assets.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_assets.main.else" (purposeCases params)
    ]
  where
    psFor t = [B updateHash, B (symbolBytes t)]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x0a

    leaf0 = assetLeafHashM polA nmA 40
    peaks1 = peaksOfM [leaf0]
    fComm = frontierCommitmentM 1 peaks1
    bal = balanceD (bytes 32 0x22) claimForcedD emptyRoot 0 emptyRoot
    nextCont = Constr 0 [I 1]

    cur0 = Constr 0 [I 1, B fComm, I 0, I (-1), B inputsHash, nextCont]
    cur1 = Constr 0 [I 1, B fComm, I 1, I (-1), B inputsHash, nextCont]
    st0 = foldStateD bal cur0
    st1 = foldStateD bal cur1

    pending = Constr 0 [B (polA <> nmA), I (-40), B ownScript, cur1]
    txSel = stepTx tName [] st0 updateHash (foldStateD bal pending)
    actSel = Constr 0 [B polA, B nmA, I 40, List (peakData <$> peaks1), List []]
    redSel = Constr 1 [Constr 0 [I 0, I 0, actSel]]
    redSelBadQty = Constr 1 [Constr 0 [I 0, I 0, Constr 0 [B polA, B nmA, I 41, List (peakData <$> peaks1), List []]]]

    txFin = stepTx tName [] st1 inputsHash (foldStateD bal nextCont)
    redFin = Constr 1 [Constr 0 [I 0, I 0, Constr 1 []]]
    txFinEarly = stepTx tName [] st0 inputsHash (foldStateD bal nextCont)

    cases =
      [ spend params "Select: authenticates leaf with sign -1 -> union_update" Accept txSel redSel
      , spend params "Select: rejects forged quantity" Reject txSel redSelBadQty
      , spend params "Finish: cursor == count -> next_script_hash" Accept txFin redFin
      , spend params "Finish: rejects cursor < count" Reject txFinEarly redFin
      , spend params "D1: trailing field on Args" d1Trailing txFin (addTrailing redFin)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txFin) redFin
      ]
        <> cancelCases psFor tName (some st0)
        <> continueCases "Finish" params threadCs tName txFin (reIndex inputsHash 0 [Constr 1 []])

-- =============================================================================
-- 11. union_field_grammar.main

unionFieldGrammarTests :: Ledger -> TestTree
unionFieldGrammarTests ledger =
  testGroup
    "value_not_preserved/union_field_grammar.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_field_grammar.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_field_grammar.main.else" (purposeCases params)
    ]
  where
    psFor t = [B outputsHash, B mintHash, B fpPolicy, B (symbolBytes t)]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x0b

    out1 = outputCborM entAddr 5_000_000 []
    outs17 = replicate 17 out1
    mint1 = mintItemCborM polA [(nmA, 10)]
    tf = mkTxFixture baseBody {bOutputs = [out1], bMint = [mint1]}
    tf17 = mkTxFixture baseBody {bOutputs = outs17}

    bal = balanceD tf.tfTxId claimForcedD emptyRoot 0 emptyRoot
    bal17 = balanceD tf17.tfTxId claimForcedD emptyRoot 0 emptyRoot

    opOut = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 2))
    opMint = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 5))
    op17 = bodyOpening tf17.tfCompactForced (inlineC (tf17.tfFields !! 2))

    wOut0 = walkDigest (walkCpAt tf.tfTxId 2 [out1] 0)
    wMint0 = walkDigest (walkCpAt tf.tfTxId 5 [mint1] 0)
    g17_16 = gramCpAt tf17.tfTxId 2 outs17 16
    w17_0 = walkDigest (walkCpAt tf17.tfTxId 2 outs17 0)

    -- Field 2 complete in 1 batch
    stG2 = foldStateD bal (Constr 0 [I 2, none])
    stOutDone = foldStateD bal (Constr 0 [I 2, B wOut0, B ownScript])
    txF2 = stepTx tName [] stG2 outputsHash stOutDone
    redF2 = Constr 1 [Constr 0 [I 0, I 0, opOut, B ""]]
    redF2BadCp = Constr 1 [Constr 0 [I 0, I 0, opOut, B "x"]]

    -- Field 5 complete in 1 batch
    stG5 = foldStateD bal (Constr 0 [I 5, none])
    stMintDone = foldStateD bal (Constr 0 [Constr 0 [I 5, B wMint0, B ownScript], none, none])
    txF5 = stepTx tName [] stG5 mintHash stMintDone
    redF5 = Constr 1 [Constr 0 [I 0, I 0, opMint, B ""]]

    -- Field 2 with 17 items: batch 1 self-loops at 16, batch 2 resumes and completes!
    st17Start = foldStateD bal17 (Constr 0 [I 2, none])
    st17Mid = foldStateD bal17 (Constr 0 [I 2, some (B (grammarDigest g17_16))])
    st17Done = foldStateD bal17 (Constr 0 [I 2, B w17_0, B ownScript])
    tx17Batch1 = stepTx tName [] st17Start ownScript st17Mid
    red17Batch1 = Constr 1 [Constr 0 [I 0, I 0, op17, B ""]]
    tx17Batch2 = stepTx tName [] st17Mid outputsHash st17Done
    red17Batch2 = Constr 1 [Constr 0 [I 0, I 0, op17, B g17_16]]

    -- Bad field index 0
    stG0 = foldStateD bal (Constr 0 [I 0, none])
    txBadIdx = stepTx tName [] stG0 outputsHash stOutDone

    cases =
      [ spend params "field 2 (1 item): fresh open completes -> union_outputs" Accept txF2 redF2
      , spend params "field 5 (1 item): fresh open completes -> union_mint" Accept txF5 redF5
      , spend params "field 2 (17 items): batch 1 (16/17) self-loops with checkpoint hash" Accept tx17Batch1 red17Batch1
      , spend params "field 2 (17 items): batch 2 resumes and completes -> union_outputs" Accept tx17Batch2 red17Batch2
      , spend params "rejects non-empty checkpoint_bytes on None" Reject txF2 redF2BadCp
      , spend params "rejects field_index 0" Reject txBadIdx redF2
      , spend params "D1: trailing field on Args" d1Trailing txF2 (addTrailing redF2)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txF2) redF2
      ]
        <> cancelCases psFor tName (some stG2)
        <> continueCases "Args" params threadCs tName txF2 (reIndex outputsHash 0 [opOut, B ""])

-- =============================================================================
-- 12. union_outputs.main

unionOutputsTests :: Ledger -> TestTree
unionOutputsTests ledger =
  testGroup
    "value_not_preserved/union_outputs.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_outputs.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_outputs.main.else" (purposeCases params)
    ]
  where
    psFor t = [B outScanHash, B fpPolicy, B (symbolBytes t)]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x0c

    out0 = outputCborM entAddr 5_000_000 []
    tf = mkTxFixture baseBody {bOutputs = [out0]}
    raw2 = tf.tfFields !! 2
    hdrLen = toInteger (BS.length (arrayHeader 1))
    itemOff = hdrLen + toInteger (BS.length (encItem out0) - BS.length out0)
    itemLen = toInteger (BS.length out0)
    cp0 = walkCpAt tf.tfTxId 2 [out0] 0
    cp1 = walkCpAt tf.tfTxId 2 [out0] 1
    op2 = bodyOpening tf.tfCompactForced (inlineC raw2)
    bal = balanceD tf.tfTxId claimForcedD emptyRoot 0 emptyRoot

    st0 = foldStateD bal (Constr 0 [I 2, B (walkDigest cp0), B grammarHash])
    itemD =
      Constr
        0
        [ I (toInteger (BS.length raw2))
        , List [B (blake raw2)]
        , I 0
        , I itemOff
        , I itemLen
        , B (walkDigest cp0)
        , B (walkDigest cp1)
        , B ownScript
        , B grammarHash
        ]
    stScan = foldStateD bal (Constr 0 [itemD, fst initialScanCtrl])
    st1 = foldStateD bal (Constr 0 [I 2, B (walkDigest cp1), B grammarHash])
    stGram5 = foldStateD bal (Constr 0 [I 5, none])

    txNext = stepTx tName [] st0 outScanHash stScan
    red0 = Constr 1 [Constr 0 [I 0, I 0, op2, B cp0]]
    txDone = stepTx tName [] st1 grammarHash stGram5
    red1 = Constr 1 [Constr 0 [I 0, I 0, op2, B cp1]]
    txBadIdx = stepTx tName [] (foldStateD bal (Constr 0 [I 5, B (walkDigest cp0), B grammarHash])) outScanHash stScan

    cases =
      [ spend params "non-complete -> OutputScan with initial control & chunk hashes" Accept txNext red0
      , spend params "complete -> FieldGrammar(5, None)" Accept txDone red1
      , spend params "rejects field_index != 2" Reject txBadIdx red0
      , spend params "D1: trailing field on Args" d1Trailing txNext (addTrailing red0)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txNext) red0
      ]
        <> cancelCases psFor tName (some st0)
        <> continueCases "Args" params threadCs tName txNext (reIndex outScanHash 0 [op2, B cp0])

-- =============================================================================
-- 13. union_output_scan.main

unionOutputScanTests :: Ledger -> TestTree
unionOutputScanTests ledger =
  testGroup
    "value_not_preserved/union_output_scan.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_output_scan.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_output_scan.main.else" (purposeCases params)
    ]
  where
    psFor t = [B assetsHash, B (symbolBytes t)]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x0d

    out0 = outputCborM entAddr 5_000_000 []
    raw2 = fieldOf [out0]
    hdrLen = toInteger (BS.length (arrayHeader 1))
    itemOff = hdrLen + toInteger (BS.length (encItem out0) - BS.length out0)
    itemLen = toInteger (BS.length out0)
    dig = blake raw2
    balIn = balanceD (bytes 32 0x11) claimForcedD emptyRoot 10_000_000 emptyRoot
    balOut = balanceD (bytes 32 0x11) claimForcedD emptyRoot 5_000_000 emptyRoot

    itemD =
      Constr
        0
        [ I (toInteger (BS.length raw2))
        , List [B dig]
        , I 0
        , I itemOff
        , I itemLen
        , B (bytes 32 0x01)
        , B (bytes 32 0x02)
        , B outputsHash
        , B grammarHash
        ]
    st0 = foldStateD balIn (Constr 0 [itemD, fst initialScanCtrl])
    emptyFComm = frontierCommitmentM 0 []
    stDone =
      foldStateD
        balOut
        (Constr 0 [I 0, B emptyFComm, I 0, I (-1), B outputsHash, Constr 0 [I 2, B (bytes 32 0x02), B grammarHash]])

    -- For ADA-only output (map 2 entries): stage 0 -> 1 -> 4 -> finish -> 7 (3 steps!)
    -- Budget 4 finishes in 1 tx!
    carrInl = Constr 0 [List [B raw2]]
    carrRef = Constr 1 [List [I 0]]
    txInlDone = stepTx tName [] st0 assetsHash stDone
    redInlDone = Constr 1 [Constr 0 [I 0, I 0, carrInl, I 4]]

    txRefDone = stepTx tName [rawIn 0 (B raw2)] st0 assetsHash stDone
    redRefDone = Constr 1 [Constr 0 [I 0, I 0, carrRef, I 4]]

    redBudget0 = Constr 1 [Constr 0 [I 0, I 0, carrInl, I 0]]
    redBudget5 = Constr 1 [Constr 0 [I 0, I 0, carrInl, I 5]]
    redBadChunk = Constr 1 [Constr 0 [I 0, I 0, Constr 0 [List [B (BS.replicate (BS.length raw2) 0)]], I 4]]

    cases =
      [ spend params "InlineChunks budget 4 completes ADA output -> union_assets (-lovelace, sign -1)" Accept txInlDone redInlDone
      , spend params "ReferencedChunks budget 4 completes ADA output -> union_assets" Accept txRefDone redRefDone
      , spend params "rejects budget 0" Reject txInlDone redBudget0
      , spend params "rejects budget 5 (> 4)" Reject txInlDone redBudget5
      , spend params "rejects chunk with wrong hash" Reject txInlDone redBadChunk
      , spend params "D1: trailing field on Args" d1Trailing txInlDone (addTrailing redInlDone)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txInlDone) redInlDone
      ]
        <> cancelCases psFor tName (some st0)
        <> continueCases "Args" params threadCs tName txInlDone (reIndex assetsHash 0 [carrInl, I 4])

-- =============================================================================
-- 14. union_mint.main

unionMintTests :: Ledger -> TestTree
unionMintTests ledger =
  testGroup
    "value_not_preserved/union_mint.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_mint.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_mint.main.else" (purposeCases params)
    ]
  where
    psFor t = [B updateHash, B terminalHash, B fpPolicy, B (symbolBytes t)]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x0e

    mItem = mintItemCborM polA [(nmA, 15)]
    tf = mkTxFixture baseBody {bMint = [mItem]}
    raw5 = tf.tfFields !! 5
    hdrLen = toInteger (BS.length (arrayHeader 1))
    itemOff = hdrLen + toInteger (BS.length (encItem mItem) - BS.length mItem)
    itemLen = toInteger (BS.length mItem)
    -- `82 58 1c <28> a1` = 32 bytes consumed for policy_header
    polHdrLen = 32
    cp0 = walkCpAt tf.tfTxId 5 [mItem] 0
    cp1 = walkCpAt tf.tfTxId 5 [mItem] 1
    op5 = bodyOpening tf.tfCompactForced (inlineC raw5)
    bal = balanceD tf.tfTxId claimForcedD emptyRoot 0 emptyRoot

    fc0 = Constr 0 [I 5, B (walkDigest cp0), B grammarHash]
    fc1 = Constr 0 [I 5, B (walkDigest cp1), B grammarHash]

    actStart = Constr 0 [I itemOff, I itemLen, B (walkDigest cp1), B polA, I polHdrLen, I 1, none]
    actAfterAsset = Constr 0 [I itemOff, I itemLen, B (walkDigest cp1), B polA, I itemLen, I 0, some (B nmA)]

    stStart = foldStateD bal (Constr 0 [fc0, none, none])
    stPolOpen = foldStateD bal (Constr 0 [fc0, none, some actStart])
    stAfterAsset = foldStateD bal (Constr 0 [fc0, none, some actAfterAsset])
    stPolClosed = foldStateD bal (Constr 0 [fc1, some (B polA), none])
    stComplete = foldStateD bal (Constr 0 [])

    pendingD = Constr 0 [B (polA <> nmA), I 15, B ownScript, Constr 0 [fc0, none, some actAfterAsset]]

    txOpenPol = stepTx tName [] stStart ownScript stPolOpen
    red0 = Constr 1 [Constr 0 [I 0, I 0, op5, B cp0]]

    txReadAsset = stepTx tName [] stPolOpen updateHash (foldStateD bal pendingD)
    txClosePol = stepTx tName [] stAfterAsset ownScript stPolClosed
    txFinish = stepTx tName [] stPolClosed terminalHash stComplete
    red1 = Constr 1 [Constr 0 [I 0, I 0, op5, B cp1]]

    -- Non-ascending policy rejected (prev_policy = polB > polA)
    stBadOrder = foldStateD bal (Constr 0 [fc0, some (B polB), none])
    txBadOrder = stepTx tName [] stBadOrder ownScript (foldStateD bal (Constr 0 [fc0, some (B polB), some actStart]))

    cases =
      [ spend params "None + non-complete -> opens policy header (self-loop)" Accept txOpenPol red0
      , spend params "Some + remaining > 0 -> reads asset -> union_update" Accept txReadAsset red0
      , spend params "Some + remaining == 0 -> closes policy (self-loop)" Accept txClosePol red0
      , spend params "None + complete -> union_terminal Complete" Accept txFinish red1
      , spend params "rejects non-ascending policy order" Reject txBadOrder red0
      , spend params "D1: trailing field on Args" d1Trailing txFinish (addTrailing red1)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txFinish) red1
      ]
        <> cancelCases psFor tName (some stStart)
        <> continueCases "Args" params threadCs tName txFinish (reIndex terminalHash 0 [op5, B cp1])

-- =============================================================================
-- 15. union_update.main

unionUpdateTests :: Ledger -> TestTree
unionUpdateTests ledger =
  testGroup
    "value_not_preserved/union_update.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_update.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_update.main.else" (purposeCases params)
    ]
  where
    psFor t = [B (symbolBytes t)]
    params = psFor threadCs
    tName = BS.pack cat4 <> bytes 28 0x0f

    unit = polA <> nmA
    root40 = singleLeafRoot unit (serialise (I 40))
    root30 = singleLeafRoot unit (serialise (I 30))
    nextCont = Constr 0 [I 99]

    mkBal r = balanceD (bytes 32 0x11) claimForcedD emptyRoot 0 r
    mkPend q = Constr 0 [B unit, I q, B assetsHash, nextCont]

    -- 1. Insert (old_delta = 0, qty = 40)
    txIns = stepTx tName [] (foldStateD (mkBal nullRoot) (mkPend 40)) assetsHash (foldStateD (mkBal root40) nextCont)
    redIns = Constr 1 [Constr 0 [I 0, I 0, I 0, List [], B ""]]

    -- 2. Update (old_delta = 40, qty = -10 -> 30)
    txUpd = stepTx tName [] (foldStateD (mkBal root40) (mkPend (-10))) assetsHash (foldStateD (mkBal root30) nextCont)
    redUpd = Constr 1 [Constr 0 [I 0, I 0, I 40, List [], B ""]]

    -- 3. Delete (old_delta = 30, qty = -30 -> nullRoot)
    txDel = stepTx tName [] (foldStateD (mkBal root30) (mkPend (-30))) assetsHash (foldStateD (mkBal nullRoot) nextCont)
    redDel = Constr 1 [Constr 0 [I 0, I 0, I 30, List [], B ""]]

    -- Rejects: qty == 0, wrong old_delta
    txZeroQty = stepTx tName [] (foldStateD (mkBal nullRoot) (mkPend 0)) assetsHash (foldStateD (mkBal nullRoot) nextCont)
    redWrongOld = Constr 1 [Constr 0 [I 0, I 0, I 41, List [], B ""]]

    cases =
      [ spend params "Insert (old=0, qty=40) -> singleLeafRoot(40)" Accept txIns redIns
      , spend params "Update (old=40, qty=-10) -> singleLeafRoot(30)" Accept txUpd redUpd
      , spend params "Delete (old=30, qty=-30) -> nullRoot" Accept txDel redDel
      , spend params "rejects quantity == 0" Reject txZeroQty redIns
      , spend params "rejects wrong old_delta on update" Reject txUpd redWrongOld
      , spend params "D1: trailing field on Args" d1Trailing txIns (addTrailing redIns)
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txIns) redIns
      ]
        <> cancelCases psFor tName (some (foldStateD (mkBal nullRoot) (mkPend 40)))
        <> continueCases "Args" params threadCs tName txIns (reIndex assetsHash 0 [I 0, List [], B ""])

-- =============================================================================
-- 16. union_terminal.main

unionTerminalTests :: Ledger -> TestTree
unionTerminalTests ledger =
  testGroup
    "value_not_preserved/union_terminal.main"
    [ differentialPort ledger "fraud_proofs/value_not_preserved/union_terminal.main.spend" cases
    , differentialPort ledger "fraud_proofs/value_not_preserved/union_terminal.main.else" (purposeCases params)
    ]
  where
    r = roles
    psFor t = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes t)]
    params = psFor r.threadPolicy
    tName = BS.pack cat4 <> bytes 28 0x10
    badName = BS.pack [0x00, 0x00, 0x00, 0x18] <> bytes 28 0x10

    unit = polA <> nmA
    rootNeg10 = singleLeafRoot unit (serialise (I (-10)))
    rootPos10 = singleLeafRoot unit (serialise (I 10))
    witNeg10 = some (Constr 0 [I (-10), List []])
    witPos10 = some (Constr 0 [I 10, List []])

    stForOk = foldStateD (balanceD (bytes 32 0x11) claimForcedD emptyRoot 0 nullRoot) (Constr 0 [])
    stForBadLove = foldStateD (balanceD (bytes 32 0x11) claimForcedD emptyRoot 1 nullRoot) (Constr 0 [])
    stForBadRoot = foldStateD (balanceD (bytes 32 0x11) claimForcedD emptyRoot 0 rootPos10) (Constr 0 [])

    stAdaInfOk = foldStateD (balanceD (bytes 32 0x11) (claimAccD adaAssetD dirInflatedD) emptyRoot (-5) nullRoot) (Constr 0 [])
    stAdaInfZero = foldStateD (balanceD (bytes 32 0x11) (claimAccD adaAssetD dirInflatedD) emptyRoot 0 nullRoot) (Constr 0 [])

    stTokInfOk = foldStateD (balanceD (bytes 32 0x11) (claimAccD tokAD dirInflatedD) emptyRoot 0 rootNeg10) (Constr 0 [])
    stTokDefOk = foldStateD (balanceD (bytes 32 0x11) (claimAccD tokAD dirDeflatedD) emptyRoot 0 rootPos10) (Constr 0 [])
    stForAccAdaInf = foldStateD (balanceD (bytes 32 0x11) (claimForcedAccD adaAssetD dirInflatedD) emptyRoot (-99_995_200_000_000) nullRoot) (Constr 0 [])
    stForAccAdaBalInf = foldStateD (balanceD (bytes 32 0x11) (claimForcedAccD adaAssetD dirInflatedD) emptyRoot 0 nullRoot) (Constr 0 [])
    stForAccAdaBalDef = foldStateD (balanceD (bytes 32 0x11) (claimForcedAccD adaAssetD dirDeflatedD) emptyRoot 0 nullRoot) (Constr 0 [])
    stForAccTokInf = foldStateD (balanceD (bytes 32 0x11) (claimForcedAccD tokAD dirInflatedD) emptyRoot 0 rootNeg10) (Constr 0 [])
    stForAccTokDef = foldStateD (balanceD (bytes 32 0x11) (claimForcedAccD tokAD dirDeflatedD) emptyRoot 0 rootPos10) (Constr 0 [])
    stNotComplete = foldStateD (balanceD (bytes 32 0x11) claimForcedD emptyRoot 0 nullRoot) (Constr 1 [])

    finTx nm st = finalizeBaseTx nm (some st) []
    finRed tx wit = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr r.proofAddress tx), I (redeemerAt tx (Minting r.proofPolicy)), wit]]

    txForOk = finTx tName stForOk
    txForBadLove = finTx tName stForBadLove
    txForBadRoot = finTx tName stForBadRoot
    txAdaOk = finTx tName stAdaInfOk
    txAdaZero = finTx tName stAdaInfZero
    txTokInf = finTx tName stTokInfOk
    txTokDef = finTx tName stTokDefOk
    txForAccAdaInf = finTx tName stForAccAdaInf
    txForAccAdaBalInf = finTx tName stForAccAdaBalInf
    txForAccAdaBalDef = finTx tName stForAccAdaBalDef
    txForAccTokInf = finTx tName stForAccTokInf
    txForAccTokDef = finTx tName stForAccTokDef
    txBadCat = finTx badName stForOk
    txNotComp = finTx tName stNotComplete

    cases =
      [ spend params "ForcedConservation: lovelace==0 & empty asset root -> convicts" Accept txForOk (finRed txForOk none)
      , spend params "ForcedConservation: rejects nonzero lovelace" Reject txForBadLove (finRed txForBadLove none)
      , spend params "ForcedConservation: rejects non-empty asset root" Reject txForBadRoot (finRed txForBadRoot none)
      , spend params "ForcedConservation: rejects Some witness" Reject txForOk (finRed txForOk witNeg10)
      , spend params "AcceptedImbalance ADA inflated (delta=-5) -> convicts" Accept txAdaOk (finRed txAdaOk none)
      , spend params "AcceptedImbalance ADA inflated (delta=0) -> rejects" Reject txAdaZero (finRed txAdaZero none)
      , spend params "AcceptedImbalance Token inflated (delta=-10) -> convicts" Accept txTokInf (finRed txTokInf witNeg10)
      , spend params "AcceptedImbalance Token deflated (delta=+10) -> convicts" Accept txTokDef (finRed txTokDef witPos10)
      , spend params "AcceptedImbalance Token: rejects missing witness" Reject txTokInf (finRed txTokInf none)
      , spend params "ForcedAcceptedImbalance ADA inflated (100M ADA mint) -> convicts" Accept txForAccAdaInf (finRed txForAccAdaInf none)
      , spend params "ForcedAcceptedImbalance ADA balanced (delta=0, Inflated) -> rejects" Reject txForAccAdaBalInf (finRed txForAccAdaBalInf none)
      , spend params "ForcedAcceptedImbalance ADA balanced (delta=0, Deflated) -> rejects" Reject txForAccAdaBalDef (finRed txForAccAdaBalDef none)
      , spend params "ForcedAcceptedImbalance Token inflated (delta=-10) -> convicts" Accept txForAccTokInf (finRed txForAccTokInf witNeg10)
      , spend params "ForcedAcceptedImbalance Token deflated (delta=+10) -> convicts" Accept txForAccTokDef (finRed txForAccTokDef witPos10)
      , spend params "rejects wrong fraud category prefix" Reject txBadCat (finRed txBadCat none)
      , spend params "rejects non-Complete continuation" Reject txNotComp (finRed txNotComp none)
      , spend params "D1: trailing field on Args" d1Trailing txForOk (addTrailing (finRed txForOk none))
      , spend params "D2: sibling same-name thread refused" d2Sibling (mkSiblingTx tName txForOk) (finRed txForOk none)
      ]
        <> cancelCases psFor tName (some stForOk)
        <> finalizeChecks params tName (some stForOk) [] (\i o m -> Constr 1 [Constr 0 [I i, I o, I m, none]])

-- =============================================================================
-- P0-1 End-to-end ForcedAcceptedImbalance chain (100M ADA mint vs honest tx)

forcedAcceptedImbalanceChainTests :: TestTree
forcedAcceptedImbalanceChainTests =
  testGroup
    "P0-1: ForcedAcceptedImbalance end-to-end chain (ForcedTxValid)"
    [ testCase "100M ADA minted from 5 ADA on ForcedTxValid convicts across full union chain" $
        runForcedChain 100_000_000_000_000 dirInflatedD True
    , testCase "honest balanced ForcedTxValid (5 ADA -> 4.8 ADA + 0.2 ADA fee) refused under Inflated and Deflated" $ do
        runForcedChain 4_800_000 dirInflatedD False
        runForcedChain 4_800_000 dirDeflatedD False
    ]
  where
    r = roles
    tSym = symbolBytes threadCs
    scriptOf name =
      case Map.lookup name preprodScripts of
        Just s -> s
        Nothing -> error ("missing script: " <> Text.unpack name)

    evalStep title ps tx red =
      let ctx = spendingContext tx {redeemers = (Spending ownRef, red) : tx.redeemers} ownRef
       in fst (evaluated (scriptOf title) (ps <> [toData ctx]))

    assertAccept title ps tx red =
      assertBool
        ("expected " <> Text.unpack title <> " to accept")
        (maybe False (const True) (evalStep title ps tx red))

    assertReject title ps tx red =
      assertBool
        ("expected " <> Text.unpack title <> " to reject")
        (maybe True (const False) (evalStep title ps tx red))

    runForcedChain outLove dir expectConvict = do
      let fee = 200_000
          inLove = 5_000_000
          iTxId = bytes 32 0x77
          inp0 = inputCborM iTxId 0
          out0 = outputCborM entAddr outLove []
          tf = mkTxFixture baseBody {bInputs = [inp0], bOutputs = [out0], bMint = [], bFee = fee}
          orderKey = toData (refAt 0x29 0)
          evKey = Constr 1 [orderKey]
          descIn = descriptorCborM 0 entAddr inLove []
          preUtxosRoot = singleLeafRoot inp0 descIn
          postUtxosRoot = bytes 32 0xbb

          -- Transition trace (step 0) & event-to-step (ForcedTransaction phase = 1)
          trStep = Constr 0 [I 1, I 0, evKey, Constr 1 [], B preUtxosRoot, B postUtxosRoot, I 0, I fee]
          trPhas = singleLeafRoot (serialise (I 0)) (serialise trStep)
          trRoot = countedRoot 4 trPhas 1
          trMem = Constr 0 [Constr 4 [], B trRoot, B trPhas, I 1, I 0, trStep, List []]

          evVal = Constr 0 [I 0, Constr 1 []]
          evPhas = singleLeafRoot (serialise evKey) (serialise evVal)
          evRoot = countedRoot 5 evPhas 1
          evMem = Constr 0 [Constr 5 [], B evRoot, B evPhas, I 1, evKey, evVal, List []]

          -- ForcedTxValid leaf & header
          leaf = forcedLeaf tf Nothing
          (fPhas, fMem) = forcedMembership orderKey leaf
          hdr = headerWithRoots preUtxosRoot emptyRoot 0 fPhas 1 trRoot evRoot 1 1
          tName = threadNameFor cat4 hdr
          claim = claimForcedAccD adaAssetD dir

          -- Step 1: step_01 LaunchUnion -> union_forced_source
          tx1 =
            emptyTx
              { inputs = [threadIn tName (stepDatum none)]
              , outputs = [nextOut forSrcHash tName (stepDatum (some claim))]
              , signatories = [prover]
              }
          red1 = Constr 1 [Constr 1 [I 0, I 0, claim]]
      assertAccept
        "fraud_proofs/value_not_preserved/step_01.main.spend"
        [B step02Hash, B tSym, B hubHash, B accSrcHash, B forSrcHash]
        tx1
        red1

      -- Step 2: union_forced_source (ForcedAcceptedImbalance + ForcedTxValid) -> union_event
      let st2 = Constr 0 [B tf.tfTxId, claim, I fee, evKey, B evRoot, I 1, B trRoot, I 1]
          tx2 = stepTx tName [] claim eventHash st2
          red2 = Constr 1 [Constr 0 [I 0, I 0, hdr, fMem]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_forced_source.main.spend"
        [B eventHash, B tSym]
        tx2
        red2

      -- Step 3: union_event -> union_pre_state
      let st3 = Constr 0 [B tf.tfTxId, claim, I fee, evKey, B trRoot, I 1, I 0]
          tx3 = stepTx tName [] st2 preStateHash st3
          red3 = Constr 1 [Constr 0 [I 0, I 0, evMem]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_event.main.spend"
        [B preStateHash, B tSym]
        tx3
        red3

      -- Step 4: union_pre_state -> union_inputs (bal0: loveDelta = -fee)
      let bal0 = balanceD tf.tfTxId claim preUtxosRoot (-fee) nullRoot
          st4 = foldStateD bal0 (Constr 0 [I 0])
          tx4 = stepTx tName [] st3 inputsHash st4
          red4 = Constr 1 [Constr 0 [I 0, I 0, trMem]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_pre_state.main.spend"
        [B inputsHash, B tSym]
        tx4
        red4

      -- Step 5: union_inputs (cursor 0 < 1, forced source_kind=1) -> union_input_value
      let opIn = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 0))
          st5 = foldStateD bal0 (Constr 0 [inputDataM iTxId 0, I 0, B ownScript])
          tx5 = stepTx tName [] st4 inputValHash st5
          red5 = Constr 1 [Constr 0 [I 0, I 0, opIn]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_inputs.main.spend"
        [B inputValHash, B grammarHash, B fpPolicy, B tSym]
        tx5
        red5

      -- Step 6: union_input_value (+5 ADA) -> union_assets
      let emptyFComm = frontierCommitmentM 0 []
          bal1 = balanceD tf.tfTxId claim preUtxosRoot (-fee + inLove) nullRoot
          st6 = foldStateD bal1 (Constr 0 [I 0, B emptyFComm, I 0, I 1, B ownScript, Constr 0 [I 1]])
          tx6 = stepTx tName [] st5 assetsHash st6
          red6 = Constr 1 [Constr 0 [I 0, I 0, B descIn, List []]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_input_value.main.spend"
        [B assetsHash, B tSym]
        tx6
        red6

      -- Step 7: union_assets (Finish 0 native assets) -> union_inputs (cursor 1)
      let st7 = foldStateD bal1 (Constr 0 [I 1])
          tx7 = stepTx tName [] st6 ownScript st7
          red7 = Constr 1 [Constr 0 [I 0, I 0, Constr 1 []]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_assets.main.spend"
        [B updateHash, B tSym]
        tx7
        red7

      -- Step 8: union_inputs (cursor 1 == 1) -> union_field_grammar (outputs = field 2)
      let st8 = foldStateD bal1 (Constr 0 [I 2, none])
          tx8 = stepTx tName [] st7 grammarHash st8
          red8 = Constr 1 [Constr 0 [I 0, I 0, opIn]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_inputs.main.spend"
        [B inputValHash, B grammarHash, B fpPolicy, B tSym]
        tx8
        red8

      -- Step 9: union_field_grammar (outputs, 1 item) -> union_outputs
      let raw2 = tf.tfFields !! 2
          opOut = bodyOpening tf.tfCompactForced (inlineC raw2)
          cpOut0 = walkCpAt tf.tfTxId 2 [out0] 0
          cpOut1 = walkCpAt tf.tfTxId 2 [out0] 1
          st9 = foldStateD bal1 (Constr 0 [I 2, B (walkDigest cpOut0), B ownScript])
          tx9 = stepTx tName [] st8 outputsHash st9
          red9 = Constr 1 [Constr 0 [I 0, I 0, opOut, B ""]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_field_grammar.main.spend"
        [B outputsHash, B mintHash, B fpPolicy, B tSym]
        tx9
        red9

      -- Step 10: union_outputs (output 0) -> union_output_scan
      let hdrLen2 = toInteger (BS.length (arrayHeader 1))
          itemOff2 = hdrLen2 + toInteger (BS.length (encItem out0) - BS.length out0)
          itemLen2 = toInteger (BS.length out0)
          itemD =
            Constr
              0
              [ I (toInteger (BS.length raw2))
              , List [B (blake raw2)]
              , I 0
              , I itemOff2
              , I itemLen2
              , B (walkDigest cpOut0)
              , B (walkDigest cpOut1)
              , B ownScript
              , B ownScript
              ]
          st10 = foldStateD bal1 (Constr 0 [itemD, fst initialScanCtrl])
          tx10 = stepTx tName [] st9 outScanHash st10
          red10 = Constr 1 [Constr 0 [I 0, I 0, opOut, B cpOut0]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_outputs.main.spend"
        [B outScanHash, B fpPolicy, B tSym]
        tx10
        red10

      -- Step 11: union_output_scan (-outLove) -> union_assets
      let bal2 = balanceD tf.tfTxId claim preUtxosRoot (-fee + inLove - outLove) nullRoot
          st11 = foldStateD bal2 (Constr 0 [I 0, B emptyFComm, I 0, I (-1), B ownScript, Constr 0 [I 2, B (walkDigest cpOut1), B ownScript]])
          tx11 = stepTx tName [] st10 assetsHash st11
          red11 = Constr 1 [Constr 0 [I 0, I 0, Constr 0 [List [B raw2]], I 4]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_output_scan.main.spend"
        [B assetsHash, B tSym]
        tx11
        red11

      -- Step 12: union_assets (Finish 0 native assets) -> union_outputs (complete)
      let st12 = foldStateD bal2 (Constr 0 [I 2, B (walkDigest cpOut1), B ownScript])
          tx12 = stepTx tName [] st11 ownScript st12
          red12 = Constr 1 [Constr 0 [I 0, I 0, Constr 1 []]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_assets.main.spend"
        [B updateHash, B tSym]
        tx12
        red12

      -- Step 13: union_outputs (complete) -> union_field_grammar (mint = field 5)
      let st13 = foldStateD bal2 (Constr 0 [I 5, none])
          tx13 = stepTx tName [] st12 ownScript st13
          red13 = Constr 1 [Constr 0 [I 0, I 0, opOut, B cpOut1]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_outputs.main.spend"
        [B outScanHash, B fpPolicy, B tSym]
        tx13
        red13

      -- Step 14: union_field_grammar (mint, 0 items) -> union_mint
      let raw5 = tf.tfFields !! 5
          opMint = bodyOpening tf.tfCompactForced (inlineC raw5)
          cpMint0 = walkCpAt tf.tfTxId 5 [] 0
          st14 = foldStateD bal2 (Constr 0 [Constr 0 [I 5, B (walkDigest cpMint0), B ownScript], none, none])
          tx14 = stepTx tName [] st13 mintHash st14
          red14 = Constr 1 [Constr 0 [I 0, I 0, opMint, B ""]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_field_grammar.main.spend"
        [B outputsHash, B mintHash, B fpPolicy, B tSym]
        tx14
        red14

      -- Step 15: union_mint (0 items, complete) -> union_terminal
      let st15 = foldStateD bal2 (Constr 0 [])
          tx15 = stepTx tName [] st14 terminalHash st15
          red15 = Constr 1 [Constr 0 [I 0, I 0, opMint, B cpMint0]]
      assertAccept
        "fraud_proofs/value_not_preserved/union_mint.main.spend"
        [B updateHash, B terminalHash, B fpPolicy, B tSym]
        tx15
        red15

      -- Step 16: union_terminal -> convicts imbalanced 100M ADA mint, refuses balanced 4.8 ADA tx!
      let tx16 = finalizeBaseTx tName (some st15) []
          red16 = Constr 1 [Constr 0 [I (inputAt tx16), I (outputAtAddr r.proofAddress tx16), I (redeemerAt tx16 (Minting r.proofPolicy)), none]]
          termParams = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy)]
      if expectConvict
        then assertAccept "fraud_proofs/value_not_preserved/union_terminal.main.spend" termParams tx16 red16
        else assertReject "fraud_proofs/value_not_preserved/union_terminal.main.spend" termParams tx16 red16

-- =============================================================================
-- Top-level suite

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "value_not_preserved (P068+P069: 16 validators / 32 handlers)"
    [ step01Tests ledger
    , step02Tests ledger
    , step03Tests ledger
    , unionAcceptedSourceTests ledger
    , unionForcedSourceTests ledger
    , unionEventTests ledger
    , unionPreStateTests ledger
    , unionInputsTests ledger
    , unionInputValueTests ledger
    , unionAssetsTests ledger
    , unionFieldGrammarTests ledger
    , unionOutputsTests ledger
    , unionOutputScanTests ledger
    , unionMintTests ledger
    , unionUpdateTests ledger
    , unionTerminalTests ledger
    , forcedAcceptedImbalanceChainTests
    ]
