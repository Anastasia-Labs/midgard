{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for all nine @distinct_asset_accumulation_limit@
validators (P058):

* @family_entry.main@
* @inputs.main@
* @inputs_resolve.main@
* @input_rank.main@
* @outputs_grammar.main@
* @outputs.main@
* @mint_grammar.main@
* @mint.main@
* @terminal.main@
-}
module Validators.FaultProofs.DistinctAssetAccumulationLimit (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  arrayHeader,
  be,
  blake,
  encItem,
  grammarCheckpoint,
  grammarDigest,
  inlineC,
  walkCheckpoint,
  walkDigest,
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
cat4 = [0, 0, 0, 0x2c]

inputsHash, resolveHash, rankHash, outGramHash, outputsHash, mintGramHash, mintHash :: ByteString
inputsHash = hash28 0x71
resolveHash = hash28 0x72
rankHash = hash28 0x73
outGramHash = hash28 0x74
outputsHash = hash28 0x75
mintGramHash = hash28 0x76
mintHash = hash28 0x77

polA, polB :: ByteString
polA = bytes 28 0x11
polB = bytes 28 0x22

inpItem0, inpItem1, refItemLow, refItemHigh :: ByteString
inpItem0 = inputItem (bytes 32 0x20) 0
inpItem1 = inputItem (bytes 32 0x40) 0
refItemLow = inputItem (bytes 32 0x10) 0
refItemHigh = inputItem (bytes 32 0x50) 0

cborUint :: Integer -> ByteString
cborUint n
  | n < 24 = BS.singleton (fromInteger n)
  | n < 256 = BS.pack [0x18, fromInteger n]
  | n < 65_536 = "\x19" <> be 2 n
  | n < 4_294_967_296 = "\x1a" <> be 4 n
  | otherwise = "\x1b" <> be 8 n

cborBytes :: ByteString -> ByteString
cborBytes b =
  let n = toInteger (BS.length b)
   in ( if n < 24
          then BS.singleton (fromInteger (64 + n))
          else if n < 256 then BS.pack [0x58, fromInteger n] else "\x59" <> be 2 n
      )
        <> b

-- | Canonical output with 0, 1, or 2 policies (multi-asset for output pause/crossing tests).
outNoAssets, outTwoPolicies :: ByteString
outNoAssets = outputItem False False 0 (bytes 28 0x31)
outTwoPolicies =
  "\xa2\x00\x58\x1d\x60"
    <> bytes 28 0x31
    <> "\x01\x82\x1a\x00\x1e\x84\x80\xa2"
    <> "\x58\x1c"
    <> polA
    <> "\xa2\x41\x61\x01\x41\x62\x02"
    <> "\x58\x1c"
    <> polB
    <> "\xa1\x41\x63\x01"

-- | Mint items: policy A with 2 assets, policy B with 3 assets.
mintItemA, mintItemB :: ByteString
mintItemA = "\x82\x58\x1c" <> polA <> "\xa2\x41\x61\x01\x41\x62\x02"
mintItemB = "\x82\x58\x1c" <> polB <> "\xa3\x41\x63\x01\x41\x64\x02\x41\x65\x03"

txEmptySpends, txFull, txMalformedOut, txMalformedMint :: TxFixture
txEmptySpends =
  mkTxFixture
    baseBody
      { bInputs = []
      , bRefInputs = []
      , bOutputs = []
      , bMint = []
      }
txFull =
  mkTxFixture
    baseBody
      { bInputs = [inpItem0, inpItem1]
      , bRefInputs = [refItemLow, refItemHigh]
      , bOutputs = [outNoAssets, outTwoPolicies]
      , bMint = [mintItemA, mintItemB]
      }
txMalformedOut =
  mkTxFixture
    baseBody
      { bOutputs = ["\xa2\x00\x40\x01\x00", "\x00"]
      }
txMalformedMint =
  mkTxFixture
    baseBody
      { bMint = ["\x00"]
      }

-- | Canonical @LedgerOutputCommitmentV1@ descriptor with custom @asset_count@.
descriptorWithAssets :: Integer -> ByteString
descriptorWithAssets assetCnt =
  let z = bytes 32 0x00
      summary = "\x83" <> h32 z <> "\x01\x01"
   in "\x90\x01\x00\x18\x2a"
        <> h32 z
        <> cborBytes ("\x60" <> bytes 28 0x31)
        <> cborUint 2_000_000
        <> cborUint assetCnt
        <> h32 z
        <> cborUint 5
        <> "\x20\x40\x00\x40"
        <> summary
        <> summary
        <> summary

boundDFor :: TxFixture -> Data -> Bool -> ByteString -> Data
boundDFor tf sub mismatch preRoot =
  Constr 0 [sub, B tf.tfCompactNormal, Constr 0 [boolD mismatch], B preRoot]

walkCpFor :: TxFixture -> Integer -> Int -> ByteString
walkCpFor tf fieldIdx nextIdx =
  let items = case fieldIdx of
        0 -> tf.tfSpec.bInputs
        2 -> tf.tfSpec.bOutputs
        5 -> tf.tfSpec.bMint
        _ -> error "walkCpFor: unexpected field"
      fBytes = tf.tfFields !! fromInteger fieldIdx
      hdrLen = BS.length (arrayHeader (length items))
      off = hdrLen + sum (BS.length . encItem <$> take nextIdx items)
   in walkCheckpoint tf.tfTxId fieldIdx (toInteger (BS.length fBytes)) (toInteger (length items)) (toInteger nextIdx) (toInteger off)

gramCpFor :: TxFixture -> Integer -> Int -> ByteString
gramCpFor tf fieldIdx nextIdx =
  let items = case fieldIdx of
        2 -> tf.tfSpec.bOutputs
        5 -> tf.tfSpec.bMint
        _ -> error "gramCpFor: unexpected field"
      fBytes = tf.tfFields !! fromInteger fieldIdx
      hdrLen = BS.length (arrayHeader (length items))
      off = hdrLen + sum (BS.length . encItem <$> take nextIdx items)
   in grammarCheckpoint tf.tfTxId fieldIdx (blake fBytes) (toInteger (BS.length fBytes)) (toInteger (length items)) (toInteger nextIdx) (toInteger off)

cursorD :: Data -> Integer -> Integer -> ByteString -> Data
cursorD bound fi phaseTag cpHash = Constr 0 [bound, I fi, Constr phaseTag [], B cpHash]

walkStateD :: Data -> Bool -> Integer -> Data -> Integer -> Data
walkStateD cur comp cnt resOpt mIdx = Constr 0 [cur, boolD comp, I cnt, resOpt, I mIdx]

contEdit :: ByteString -> (Integer -> Integer -> Data) -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
contEdit targetH mk edit tx =
  let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress targetH) tx)
   in mk i o

-- 1. family_entry.main --------------------------------------------------------

familyEntryParams :: CurrencySymbol -> [Data]
familyEntryParams thread = [B inputsHash, B outGramHash, B (symbolBytes thread), B fpPolicy]

familyEntryCases :: [Case]
familyEntryCases =
  let name = BS.pack cat4 <> hash28 0x51
      bFull = boundDFor txFull (acceptedSubject txFull.tfTxId) False emptyRoot
      bEmpty = boundDFor txEmptySpends (acceptedSubject txEmptySpends.tfTxId) False emptyRoot
      opFull = bodyOpening txFull.tfCompactNormal (inlineC (txFull.tfFields !! 0))
      opEmpty = bodyOpening txEmptySpends.tfCompactNormal (inlineC (txEmptySpends.tfFields !! 0))
      wFull = walkStateD (cursorD bFull 0 1 (walkDigest (walkCpFor txFull 0 0))) False 0 none 0
      wEmpty = walkStateD (cursorD bEmpty 0 1 (walkDigest (walkCpFor txEmptySpends 0 0))) True 0 none 0
      mkTx inS target outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inS))]
          , outputs = [nextOut target name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed op i o = Constr 1 [Constr 0 [I i, I o, op]]
      txNonEmpty = mkTx bFull inputsHash wFull
      txEmpty = mkTx bEmpty outGramHash wEmpty
   in [ spend (familyEntryParams threadCs) "nonempty spend inputs -> inputs" Accept txNonEmpty (mkRed opFull (inputAt txNonEmpty) 0)
      , spend (familyEntryParams threadCs) "empty spend inputs -> outputs_grammar" Accept txEmpty (mkRed opEmpty (inputAt txEmpty) 0)
      , spend (familyEntryParams threadCs) "nonempty routed to outputs_grammar refused" Reject (mkTx bFull outGramHash wFull) (mkRed opFull 0 0)
      ]
        <> cancelCases familyEntryParams name (some bFull)
        <> continueCases "family_entry" (familyEntryParams threadCs) threadCs name txNonEmpty (contEdit inputsHash (mkRed opFull))

-- 2. inputs.main --------------------------------------------------------------

inputsParams :: CurrencySymbol -> [Data]
inputsParams thread = [B resolveHash, B (symbolBytes thread), B fpPolicy]

inputsCases :: [Case]
inputsCases =
  let name = BS.pack cat4 <> hash28 0x52
      b = boundDFor txFull (acceptedSubject txFull.tfTxId) False emptyRoot
      cp0 = walkCpFor txFull 0 0
      cp1 = walkCpFor txFull 0 1
      cp2 = walkCpFor txFull 0 2
      op0 = bodyOpening txFull.tfCompactNormal (inlineC (txFull.tfFields !! 0))
      inSt = walkStateD (cursorD b 0 1 (walkDigest cp0)) False 0 none 0
      out1 = Constr 0 [B ownScript, walkStateD (cursorD b 0 1 (walkDigest cp1)) False 0 none 0, I 0, List [B inpItem0]]
      out2 = Constr 0 [B ownScript, walkStateD (cursorD b 0 1 (walkDigest cp2)) True 0 none 0, I 0, List [B inpItem0, B inpItem1]]
      mkTx outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut resolveHash name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed cp bud i o = Constr 1 [Constr 0 [I i, I o, op0, B cp, I bud]]
      tx1 = mkTx out1
      tx2 = mkTx out2
   in [ spend (inputsParams threadCs) "takes 1 item (partial)" Accept tx1 (mkRed cp0 1 (inputAt tx1) 0)
      , spend (inputsParams threadCs) "takes 2 items (complete)" Accept tx2 (mkRed cp0 2 (inputAt tx2) 0)
      , spend (inputsParams threadCs) "budget 0 refused" Reject tx1 (mkRed cp0 0 (inputAt tx1) 0)
      , spend (inputsParams threadCs) "budget past end (3) refused" Reject tx2 (mkRed cp0 3 (inputAt tx2) 0)
      ]
        <> cancelCases inputsParams name (some inSt)
        <> continueCases "inputs" (inputsParams threadCs) threadCs name tx1 (contEdit resolveHash (mkRed cp0 1))

-- 3. inputs_resolve.main ------------------------------------------------------

inputsResolveParams :: CurrencySymbol -> [Data]
inputsResolveParams thread = [B rankHash, B outGramHash, B (symbolBytes thread)]

inputsResolveCases :: [Case]
inputsResolveCases =
  let name = BS.pack cat4 <> hash28 0x53
      desc10 = descriptorWithAssets 10
      desc16384 = descriptorWithAssets 16_384
      root10 = singleLeafRoot inpItem0 desc10
      rootBig = singleLeafRoot inpItem0 desc16384
      b10 = boundDFor txFull (acceptedSubject txFull.tfTxId) False root10
      bBig = boundDFor txFull (acceptedSubject txFull.tfTxId) False rootBig
      cp1 = walkDigest (walkCpFor txFull 0 1)
      cp2 = walkDigest (walkCpFor txFull 0 2)
      resumeH = inputsHash
      pend b cp comp cnt = Constr 0 [B resumeH, walkStateD (cursorD b 0 1 cp) comp cnt none 0, I 0, List [B inpItem0]]
      witD d = Constr 0 [B d, List []]
      mkTx inS target outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inS))]
          , outputs = [nextOut target name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed ws i o = Constr 1 [Constr 0 [I i, I o, List ws]]
      -- Partial batch admitted -> returns to resume_script_hash
      txPartial = mkTx (pend b10 cp1 False 5) resumeH (walkStateD (cursorD b10 0 1 cp1) False 15 none 0)
      -- Complete batch admitted at exact cap 16384 -> outputs_grammar
      txCap = mkTx (pend bBig cp2 True 0) outGramHash (walkStateD (cursorD bBig 0 1 cp2) True 16_384 none 0)
      -- Crossing (entryCount=1 + 16384 = 16385 > 16384 -> asset_index = 16383) -> input_rank
      txCross = mkTx (pend bBig cp1 False 1) rankHash (Constr 0 [bBig, I 0, B inpItem0, I 16_383])
   in [ spend (inputsResolveParams threadCs) "partial batch admitted -> resume_script_hash" Accept txPartial (mkRed [witD desc10] (inputAt txPartial) 0)
      , spend (inputsResolveParams threadCs) "exact cap 16384 complete -> outputs_grammar" Accept txCap (mkRed [witD desc16384] (inputAt txCap) 0)
      , spend (inputsResolveParams threadCs) "crossing 1 + 16384 -> input_rank (asset_index 16383)" Accept txCross (mkRed [witD desc16384] (inputAt txCross) 0)
      , spend (inputsResolveParams threadCs) "extra trailing witness on admitted batch refused" Reject txPartial (mkRed [witD desc10, witD desc10] (inputAt txPartial) 0)
      ]
        <> cancelCases inputsResolveParams name (some (pend b10 cp1 False 5))
        <> continueCases "inputs_resolve" (inputsResolveParams threadCs) threadCs name txPartial (contEdit resumeH (mkRed [witD desc10]))

-- 4. input_rank.main ----------------------------------------------------------

inputRankParams :: CurrencySymbol -> [Data]
inputRankParams thread = [B terminalHash, B (symbolBytes thread), B fpPolicy]

inputRankCases :: [Case]
inputRankCases =
  let name = BS.pack cat4 <> hash28 0x54
      b = boundDFor txFull (acceptedSubject txFull.tfTxId) False emptyRoot
      op1 = bodyOpening txFull.tfCompactNormal (inlineC (txFull.tfFields !! 1))
      -- refInputs = [refItemLow (0x10), refItemHigh (0x50)], inpItem0 = 0x20 -> rank = 1, schedule_pos = ordinal(2) + 1 = 3
      inSt = Constr 0 [b, I 2, B inpItem0, I 7]
      outSt idx = Constr 0 [b, some (Constr 0 [I idx, I 7])]
      mkTx idx =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut terminalHash name (stepDatum (some (outSt idx)))]
          , signatories = [prover]
          }
      mkRed r i o = Constr 1 [Constr 0 [I i, I o, op1, I r]]
      txOk = mkTx 3
      txBadLow = mkTx 2
      txBadHigh = mkTx 4
   in [ spend (inputRankParams threadCs) "exact rank 1 between refItemLow and refItemHigh -> terminal" Accept txOk (mkRed 1 (inputAt txOk) 0)
      , spend (inputRankParams threadCs) "too-low rank 0 refused" Reject txBadLow (mkRed 0 (inputAt txBadLow) 0)
      , spend (inputRankParams threadCs) "too-high rank 2 refused" Reject txBadHigh (mkRed 2 (inputAt txBadHigh) 0)
      ]
        <> cancelCases inputRankParams name (some inSt)
        <> continueCases "input_rank" (inputRankParams threadCs) threadCs name txOk (contEdit terminalHash (mkRed 1))

-- 5. outputs_grammar.main -----------------------------------------------------

outputsGrammarParams :: CurrencySymbol -> [Data]
outputsGrammarParams thread = [B outputsHash, B mintGramHash, B (symbolBytes thread), B fpPolicy]

outputsGrammarCases :: [Case]
outputsGrammarCases =
  let name = BS.pack cat4 <> hash28 0x55
      bFull = boundDFor txFull (acceptedSubject txFull.tfTxId) False emptyRoot
      bEmpty = boundDFor txEmptySpends (acceptedSubject txEmptySpends.tfTxId) False emptyRoot
      opFull = bodyOpening txFull.tfCompactNormal (inlineC (txFull.tfFields !! 2))
      opEmpty = bodyOpening txEmptySpends.tfCompactNormal (inlineC (txEmptySpends.tfFields !! 2))
      g0 = gramCpFor txFull 2 0
      g1 = gramCpFor txFull 2 1
      gEmpty0 = gramCpFor txEmptySpends 2 0
      w0 = walkCpFor txFull 2 0
      wEmpty0 = walkCpFor txEmptySpends 2 0
      stSpendDone b = walkStateD (cursorD b 0 1 (bytes 32 0x01)) True 10 none 0
      stCert b cp = walkStateD (cursorD b 2 0 (grammarDigest cp)) False 10 none 0
      stWalk b cp comp = walkStateD (cursorD b 2 1 (walkDigest cp)) comp 10 none 0
      mkTx inS target outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inS))]
          , outputs = [nextOut target name (stepDatum (some outS))]
          , signatories = [prover]
          }
      openRed op i o = Constr 1 [Constr 0 [I i, I o, op]]
      certRed op cp bud i o = Constr 1 [Constr 1 [I i, I o, op, B cp, I bud]]
      txOpen = mkTx (stSpendDone bFull) ownScript (stCert bFull g0)
      txCertPart = mkTx (stCert bFull g0) ownScript (stCert bFull g1)
      txCertDone = mkTx (stCert bFull g1) outputsHash (stWalk bFull w0 False)
      txCertEmpty = mkTx (stCert bEmpty gEmpty0) mintGramHash (stWalk bEmpty wEmpty0 True)
   in [ spend (outputsGrammarParams threadCs) "Open field 2 after complete field 0 -> ownScript" Accept txOpen (openRed opFull (inputAt txOpen) 0)
      , spend (outputsGrammarParams threadCs) "Certify partial (0 -> 1) -> ownScript" Accept txCertPart (certRed opFull g0 1 (inputAt txCertPart) 0)
      , spend (outputsGrammarParams threadCs) "Certify complete nonempty (1 -> 2) -> outputs" Accept txCertDone (certRed opFull g1 1 (inputAt txCertDone) 0)
      , spend (outputsGrammarParams threadCs) "Certify complete empty -> mint_grammar" Accept txCertEmpty (certRed opEmpty gEmpty0 1 (inputAt txCertEmpty) 0)
      , spend (outputsGrammarParams threadCs) "Certify empty field with zero budget refused" Reject txCertEmpty (certRed opEmpty gEmpty0 0 (inputAt txCertEmpty) 0)
      ]
        <> cancelCases outputsGrammarParams name (some (stCert bFull g0))
        <> continueCases "outputs_grammar" (outputsGrammarParams threadCs) threadCs name txCertDone (contEdit outputsHash (certRed opFull g1 1))

-- 6. outputs.main -------------------------------------------------------------

outputsParams :: CurrencySymbol -> [Data]
outputsParams thread = [B mintGramHash, B terminalHash, B (symbolBytes thread), B fpPolicy]

outputsCases :: [Case]
outputsCases =
  let name = BS.pack cat4 <> hash28 0x56
      b = boundDFor txFull (acceptedSubject txFull.tfTxId) False emptyRoot
      op2 = bodyOpening txFull.tfCompactNormal (inlineC (txFull.tfFields !! 2))
      cp0 = walkCpFor txFull 2 0
      cp1 = walkCpFor txFull 2 1
      cp2 = walkCpFor txFull 2 2
      -- Output 0 (outNoAssets): 0 assets, costs 1 unit to open -> advances to cp1
      -- Output 1 (outTwoPolicies): polA (2 assets) + polB (1 asset) = 3 entries
      -- Budget 2 on outTwoPolicies: open(1) + polA(1) -> pauses with assets_remaining=2, entry_count=+2!
      inAt0 cnt = walkStateD (cursorD b 2 1 (walkDigest cp0)) False cnt none 0
      inAt1 cnt resOpt = walkStateD (cursorD b 2 1 (walkDigest cp1)) False cnt resOpt 0
      -- Offset right after polA's map header (\xa2) inside outTwoPolicies:
      -- 2 (map+k0) + 31 (58 1d + 29 addr) + 2 (k1+82) + 5 (1a coin) + 1 (a2 polMap) + 30 (58 1c polA) + 1 (a2 assetMap) = 72
      pauseRes = Constr 0 [I 72, I 1, I 2, I 2]
      mkTx inS target outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inS))]
          , outputs = [nextOut target name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed cp bud i o = Constr 1 [Constr 0 [I i, I o, op2, B cp, I bud]]
      -- Walk both outputs in one shot (budget 10): entry_count 0 -> 3, complete -> mint_grammar
      txAll = mkTx (inAt0 0) mintGramHash (walkStateD (cursorD b 2 1 (walkDigest cp2)) True 3 none 0)
      -- Pause inside outTwoPolicies (budget 2 at cp1) -> loops to ownScript with OutputResumeV1
      txPause = mkTx (inAt1 0 none) ownScript (inAt1 2 (some pauseRes))
      -- Resume outTwoPolicies from pauseRes (budget 3: skip 2 assets + read polB) -> mint_grammar
      txResume = mkTx (inAt1 2 (some pauseRes)) mintGramHash (walkStateD (cursorD b 2 1 (walkDigest cp2)) True 3 none 0)
      -- Crossing at outTwoPolicies polA (entryCount = 16383 + 2 > 16384 -> asset_index = 1) -> terminal
      txCross = mkTx (inAt1 16_383 none) terminalHash (Constr 0 [b, some (Constr 1 [I 1, I 1])])
      -- Direction B malformed outputs -> terminal (crossing = None)
      fSubOut = forcedSubject txMalformedOut.tfTxId (bytes 32 0x77) (Just (Constr 43 [I 0, I 0]))
      bMalfOutB = Constr 0 [fSubOut, B txMalformedOut.tfCompactForced, Constr 0 [boolD False], B emptyRoot]
      opMalfOutB = bodyOpening txMalformedOut.tfCompactForced (inlineC (txMalformedOut.tfFields !! 2))
      cpMalfOut0 = walkCpFor txMalformedOut 2 0
      cpMalfOut1 = walkCpFor txMalformedOut 2 1
      inMalfOutB0 = walkStateD (cursorD bMalfOutB 2 1 (walkDigest cpMalfOut0)) False 0 none 0
      inMalfOutB1 = walkStateD (cursorD bMalfOutB 2 1 (walkDigest cpMalfOut1)) False 0 none 0
      txMalfOutB0 = mkTx inMalfOutB0 terminalHash (Constr 0 [bMalfOutB, none])
      txMalfOutB1 = mkTx inMalfOutB1 terminalHash (Constr 0 [bMalfOutB, none])
      -- Direction A malformed output -> refused
      bMalfOutA = boundDFor txMalformedOut (acceptedSubject txMalformedOut.tfTxId) False emptyRoot
      opMalfOutA = bodyOpening txMalformedOut.tfCompactNormal (inlineC (txMalformedOut.tfFields !! 2))
      inMalfOutA0 = walkStateD (cursorD bMalfOutA 2 1 (walkDigest cpMalfOut0)) False 0 none 0
      txMalfOutA0 = mkTx inMalfOutA0 terminalHash (Constr 0 [bMalfOutA, none])
      mkRedOp op cp bud i o = Constr 1 [Constr 0 [I i, I o, op, B cp, I bud]]
   in [ spend (outputsParams threadCs) "counts both outputs in one shot -> mint_grammar" Accept txAll (mkRed cp0 10 (inputAt txAll) 0)
      , spend (outputsParams threadCs) "pauses mid-output with OutputResumeV1 -> ownScript" Accept txPause (mkRed cp1 2 (inputAt txPause) 0)
      , spend (outputsParams threadCs) "resumes paused output to completion -> mint_grammar" Accept txResume (mkRed cp1 3 (inputAt txResume) 0)
      , spend (outputsParams threadCs) "crossing at output 1 asset 1 -> terminal" Accept txCross (mkRed cp1 10 (inputAt txCross) 0)
      , spend (outputsParams threadCs) "Direction B: malformed output a200400100 -> terminal None" Accept txMalfOutB0 (mkRedOp opMalfOutB cpMalfOut0 5 (inputAt txMalfOutB0) 0)
      , spend (outputsParams threadCs) "Direction B: malformed output 0x00 -> terminal None" Accept txMalfOutB1 (mkRedOp opMalfOutB cpMalfOut1 5 (inputAt txMalfOutB1) 0)
      , spend (outputsParams threadCs) "Direction A: malformed output refused" Reject txMalfOutA0 (mkRedOp opMalfOutA cpMalfOut0 5 (inputAt txMalfOutA0) 0)
      , spend (outputsParams threadCs) "budget 0 refused" Reject txAll (mkRed cp0 0 (inputAt txAll) 0)
      ]
        <> cancelCases outputsParams name (some (inAt0 0))
        <> continueCases "outputs" (outputsParams threadCs) threadCs name txAll (contEdit mintGramHash (mkRed cp0 10))

-- 7. mint_grammar.main --------------------------------------------------------

mintGrammarParams :: CurrencySymbol -> [Data]
mintGrammarParams thread = [B mintHash, B terminalHash, B (symbolBytes thread), B fpPolicy]

mintGrammarCases :: [Case]
mintGrammarCases =
  let name = BS.pack cat4 <> hash28 0x57
      bFull = boundDFor txFull (acceptedSubject txFull.tfTxId) False emptyRoot
      bEmpty = boundDFor txEmptySpends (acceptedSubject txEmptySpends.tfTxId) False emptyRoot
      opFull = bodyOpening txFull.tfCompactNormal (inlineC (txFull.tfFields !! 5))
      opEmpty = bodyOpening txEmptySpends.tfCompactNormal (inlineC (txEmptySpends.tfFields !! 5))
      g0 = gramCpFor txFull 5 0
      gEmpty0 = gramCpFor txEmptySpends 5 0
      w0 = walkCpFor txFull 5 0
      stOutDone b = walkStateD (cursorD b 2 1 (bytes 32 0x02)) True 3 none 0
      stCert b cp = walkStateD (cursorD b 5 0 (grammarDigest cp)) False 3 none 0
      stWalk b cp = walkStateD (cursorD b 5 1 (walkDigest cp)) False 3 none 0
      mkTx inS target outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inS))]
          , outputs = [nextOut target name (stepDatum (some outS))]
          , signatories = [prover]
          }
      openRed op i o = Constr 1 [Constr 0 [I i, I o, op]]
      certRed op cp bud i o = Constr 1 [Constr 1 [I i, I o, op, B cp, I bud]]
      txOpen = mkTx (stOutDone bFull) ownScript (stCert bFull g0)
      txCertNonEmpty = mkTx (stCert bFull g0) mintHash (stWalk bFull w0)
      txCertEmpty = mkTx (stCert bEmpty gEmpty0) terminalHash (Constr 0 [bEmpty, none])
   in [ spend (mintGrammarParams threadCs) "Open field 5 after complete field 2 -> ownScript" Accept txOpen (openRed opFull (inputAt txOpen) 0)
      , spend (mintGrammarParams threadCs) "Certify complete nonempty -> mint" Accept txCertNonEmpty (certRed opFull g0 2 (inputAt txCertNonEmpty) 0)
      , spend (mintGrammarParams threadCs) "Certify complete empty -> terminal (crossing=None)" Accept txCertEmpty (certRed opEmpty gEmpty0 1 (inputAt txCertEmpty) 0)
      ]
        <> cancelCases mintGrammarParams name (some (stCert bFull g0))
        <> continueCases "mint_grammar" (mintGrammarParams threadCs) threadCs name txCertNonEmpty (contEdit mintHash (certRed opFull g0 2))

-- 8. mint.main ----------------------------------------------------------------

mintParams :: CurrencySymbol -> [Data]
mintParams thread = [B terminalHash, B (symbolBytes thread), B fpPolicy]

mintCases :: [Case]
mintCases =
  let name = BS.pack cat4 <> hash28 0x58
      b = boundDFor txFull (acceptedSubject txFull.tfTxId) False emptyRoot
      op5 = bodyOpening txFull.tfCompactNormal (inlineC (txFull.tfFields !! 5))
      cp0 = walkCpFor txFull 5 0
      cp1 = walkCpFor txFull 5 1
      inAt0 cnt = walkStateD (cursorD b 5 1 (walkDigest cp0)) False cnt none 0
      mkTx inS target outS =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inS))]
          , outputs = [nextOut target name (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed cp bud i o = Constr 1 [Constr 0 [I i, I o, op5, B cp, I bud]]
      -- Partial 1 policy (mintItemA: 2 assets -> entryCount 3->5, mintIndex 0->2) -> ownScript
      txPart = mkTx (inAt0 3) ownScript (walkStateD (cursorD b 5 1 (walkDigest cp1)) False 5 none 2)
      -- Complete all 2 policies (budget 3) -> terminal (crossing=None)
      txDone = mkTx (inAt0 3) terminalHash (Constr 0 [b, none])
      -- Crossing on mintItemB (start entryCount=16381 -> +2=16383 -> +3=16386 > 16384 -> mint_index = 2 + (16384 - 16383) = 3)
      txCross = mkTx (inAt0 16_381) terminalHash (Constr 0 [b, some (Constr 2 [I 3])])
      -- Direction B malformed mint item 0x00 -> terminal (crossing = None)
      fSubMint = forcedSubject txMalformedMint.tfTxId (bytes 32 0x77) (Just (Constr 44 [I 0]))
      bMalfMintB = Constr 0 [fSubMint, B txMalformedMint.tfCompactForced, Constr 0 [boolD False], B emptyRoot]
      opMalfMintB = bodyOpening txMalformedMint.tfCompactForced (inlineC (txMalformedMint.tfFields !! 5))
      cpMalfMint0 = walkCpFor txMalformedMint 5 0
      inMalfMintB = walkStateD (cursorD bMalfMintB 5 1 (walkDigest cpMalfMint0)) False 0 none 0
      txMalfMintB = mkTx inMalfMintB terminalHash (Constr 0 [bMalfMintB, none])
      -- Direction A malformed mint item -> refused
      bMalfMintA = boundDFor txMalformedMint (acceptedSubject txMalformedMint.tfTxId) False emptyRoot
      opMalfMintA = bodyOpening txMalformedMint.tfCompactNormal (inlineC (txMalformedMint.tfFields !! 5))
      inMalfMintA = walkStateD (cursorD bMalfMintA 5 1 (walkDigest cpMalfMint0)) False 0 none 0
      txMalfMintA = mkTx inMalfMintA terminalHash (Constr 0 [bMalfMintA, none])
      mkRedOp op cp bud i o = Constr 1 [Constr 0 [I i, I o, op, B cp, I bud]]
   in [ spend (mintParams threadCs) "partial 1 policy -> ownScript" Accept txPart (mkRed cp0 1 (inputAt txPart) 0)
      , spend (mintParams threadCs) "exhausts field without crossing -> terminal None" Accept txDone (mkRed cp0 3 (inputAt txDone) 0)
      , spend (mintParams threadCs) "crosses in second mint policy (mint_index 3) -> terminal Some" Accept txCross (mkRed cp0 3 (inputAt txCross) 0)
      , spend (mintParams threadCs) "Direction B: malformed mint 0x00 -> terminal None" Accept txMalfMintB (mkRedOp opMalfMintB cpMalfMint0 3 (inputAt txMalfMintB) 0)
      , spend (mintParams threadCs) "Direction A: malformed mint refused" Reject txMalfMintA (mkRedOp opMalfMintA cpMalfMint0 3 (inputAt txMalfMintA) 0)
      , spend (mintParams threadCs) "budget 0 refused" Reject txPart (mkRed cp0 0 (inputAt txPart) 0)
      ]
        <> cancelCases mintParams name (some (inAt0 3))
        <> continueCases "mint" (mintParams threadCs) threadCs name txDone (contEdit terminalHash (mkRed cp0 3))

-- 9. terminal.main ------------------------------------------------------------

terminalParams :: Roles -> [Data]
terminalParams r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy)]

terminalCases :: [Case]
terminalCases =
  let name = BS.pack cat4 <> hash28 0x59
      params = terminalParams roles
      accSub = acceptedSubject txFull.tfTxId
      forRej r = forcedSubject txFull.tfTxId (bytes 32 0x77) (Just r)
      mkRed tx = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]]
      run label expect sub mismatch crossing =
        let st = Constr 0 [boundDFor txFull sub mismatch emptyRoot, crossing]
            tx = finalizeBaseTx name (some st) []
         in spend params label expect tx (mkRed tx)
      -- Reason tags: 42 InputAssetLimit, 43 OutputAssetLimit, 44 MintAssetLimit, 45 OutputMinAda (phase 12, output stage), 46 ValueNotPreserved (phase 12, stage 3)
      rInput idx a = Constr 42 [I idx, I a]
      rOutput idx a = Constr 43 [I idx, I a]
      rMint idx = Constr 44 [I idx]
      rValNotPres = Constr 46 []
      rFeeBelow = Constr 6 [] -- phase 2 (earlier!)
      cInput idx a = some (Constr 0 [I idx, I a])
      cOutput idx a = some (Constr 1 [I idx, I a])
      cMint idx = some (Constr 2 [I idx])
   in [ run "accepted + crossing -> convicts" Accept accSub False (cOutput 1 2)
      , run "accepted + no crossing -> refused" Reject accSub False none
      , run "forced InputAssetLimit(2,5) matches crossing -> justified, refused" Reject (forRej (rInput 2 5)) False (cInput 2 5)
      , run "forced InputAssetLimit(2,5) vs wrong crossing (2,6) -> convicts" Accept (forRej (rInput 2 5)) False (cInput 2 6)
      , run "forced MintAssetLimit(3) matches crossing -> justified, refused" Reject (forRej (rMint 3)) False (cMint 3)
      , run "forced MintAssetLimit(3) with no crossing -> convicts" Accept (forRej (rMint 3)) False none
      , run "forced ValueNotPreserved (later than crossing) -> convicts" Accept (forRej rValNotPres) False (cOutput 0 0)
      , run "forced FeeBelowMinimum (earlier than crossing) -> justified, refused" Reject (forRej rFeeBelow) False (cOutput 0 0)
      , run "forced ValueNotPreserved with no crossing -> justified, refused" Reject (forRej rValNotPres) False none
      , run "forced OutputAssetLimit(1,0) matches crossing -> refused" Reject (forRej (rOutput 1 0)) False (cOutput 1 0)
      ]
        <> finalizeChecks params name (some (Constr 0 [boundDFor txFull accSub False emptyRoot, cOutput 1 2])) [] (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
        <> cancelCases (\t -> terminalParams roles {threadPolicy = t}) name (some (Constr 0 [boundDFor txFull accSub False emptyRoot, cOutput 1 2]))

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "distinct_asset_accumulation_limit (P058)"
    [ diff "fraud_proofs/distinct_asset_accumulation_limit/family_entry.main" familyEntryCases (purposeCases (familyEntryParams threadCs))
    , diff "fraud_proofs/distinct_asset_accumulation_limit/inputs.main" inputsCases (purposeCases (inputsParams threadCs))
    , diff "fraud_proofs/distinct_asset_accumulation_limit/inputs_resolve.main" inputsResolveCases (purposeCases (inputsResolveParams threadCs))
    , diff "fraud_proofs/distinct_asset_accumulation_limit/input_rank.main" inputRankCases (purposeCases (inputRankParams threadCs))
    , diff "fraud_proofs/distinct_asset_accumulation_limit/outputs_grammar.main" outputsGrammarCases (purposeCases (outputsGrammarParams threadCs))
    , diff "fraud_proofs/distinct_asset_accumulation_limit/outputs.main" outputsCases (purposeCases (outputsParams threadCs))
    , diff "fraud_proofs/distinct_asset_accumulation_limit/mint_grammar.main" mintGrammarCases (purposeCases (mintGrammarParams threadCs))
    , diff "fraud_proofs/distinct_asset_accumulation_limit/mint.main" mintCases (purposeCases (mintParams threadCs))
    , diff "fraud_proofs/distinct_asset_accumulation_limit/terminal.main" terminalCases (purposeCases (terminalParams roles))
    ]
  where
    diff title spCases elCases =
      testGroup
        (show title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") elCases
        ]
