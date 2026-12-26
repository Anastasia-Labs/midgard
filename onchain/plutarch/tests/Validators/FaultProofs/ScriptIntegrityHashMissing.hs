{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for all seven @script_integrity_hash_missing@ validators
(P047):

* @step_01.main@
* @step_02.main@
* @step_03.main@
* @script_grammar.main@
* @script_scan.main@
* @redeemer_grammar.main@
* @step_04.main@
-}
module Validators.FaultProofs.ScriptIntegrityHashMissing (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  arrayHeader,
  encItem,
  grammarCheckpoint,
  grammarDigest,
  inlineC,
  rawC,
  rawIn,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.FaultProof.ScriptIntegrityHashMissing (
  scriptIntegrityHashMissingReasonTag,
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
cat4 = [0, 0, 0, 0x0e]

scriptGrammarHash, scriptScanHash, redeemerGrammarHash :: ByteString
scriptGrammarHash = hash28 0x71
scriptScanHash = hash28 0x72
redeemerGrammarHash = hash28 0x73

txPhasRoot :: ByteString
txPhasRoot = bytes 32 0x82

forcedKey :: Data
forcedKey = Constr 0 [B (bytes 32 0x75), I 19]

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise forcedKey

sihMissingReason :: Data
sihMissingReason = Constr scriptIntegrityHashMissingReasonTag []

-- Versioned script items: [lang_tag, bytes]
nativeScriptItem, plutusV3ScriptItem, midgardV1ScriptItem, malformedScriptItem :: ByteString
nativeScriptItem = "\x82\x00\x42\x01\x02"
plutusV3ScriptItem = "\x82\x03\x43\xaa\xbb\xcc"
midgardV1ScriptItem = "\x82\x18\x80\x42\xde\xad"
malformedScriptItem = "\x82\x03\x42\xaa\xbb\xff" -- trailing byte!

-- Minimal canonical redeemer item
sampleRedeemer :: ByteString
sampleRedeemer = "\x84\x00\x00\x41\x00\x82\x01\x02"

txNativeOnly, txWithPlutus, txWithMidgard, txWithRedOnly, txWithNonEmptySih, txMalformedAfterPlutus :: TxFixture
txNativeOnly = mkTxFixture baseBody {bScriptWits = [nativeScriptItem, nativeScriptItem], bRedeemers = [], bScriptIntegrityHash = emptySih}
txWithPlutus = mkTxFixture baseBody {bScriptWits = [nativeScriptItem, plutusV3ScriptItem], bRedeemers = [sampleRedeemer], bScriptIntegrityHash = emptySih}
txWithMidgard = mkTxFixture baseBody {bScriptWits = [midgardV1ScriptItem], bRedeemers = [], bScriptIntegrityHash = emptySih}
txWithRedOnly = mkTxFixture baseBody {bScriptWits = [], bRedeemers = [sampleRedeemer], bScriptIntegrityHash = emptySih}
txWithNonEmptySih = mkTxFixture baseBody {bScriptWits = [plutusV3ScriptItem], bRedeemers = [sampleRedeemer], bScriptIntegrityHash = nonEmptySih}
txMalformedAfterPlutus = mkTxFixture baseBody {bScriptWits = [plutusV3ScriptItem, malformedScriptItem], bRedeemers = [], bScriptIntegrityHash = emptySih}

tx65Scripts :: TxFixture
tx65Scripts = mkTxFixture baseBody {bScriptWits = replicate 65 nativeScriptItem, bRedeemers = [], bScriptIntegrityHash = emptySih}

gramCpFor :: TxFixture -> Integer -> Int -> ByteString
gramCpFor tf fieldIdx nextIdx =
  let items = if fieldIdx == 6 then tf.tfSpec.bScriptWits else tf.tfSpec.bRedeemers
      fBytes = tf.tfFields !! fromInteger fieldIdx
      hdrLen = BS.length (arrayHeader (length items))
      off = hdrLen + sum (BS.length . encItem <$> take nextIdx items)
   in grammarCheckpoint tf.tfTxId fieldIdx (tf.tfWitnessSetCbor `sliceFieldHash` fieldIdx) (toInteger (BS.length fBytes)) (toInteger (length items)) (toInteger nextIdx) (toInteger off)
  where
    sliceFieldHash wsCbor idx =
      -- wsCbor is 83 58 20 <f7:32> 58 20 <f6:32> 58 20 <f8:32>
      case idx of
        6 -> BS.take 32 (BS.drop 37 wsCbor)
        8 -> BS.take 32 (BS.drop 71 wsCbor)
        _ -> error "sliceFieldHash: unexpected field"

walkCpFor :: TxFixture -> Integer -> Int -> ByteString
walkCpFor tf fieldIdx nextIdx =
  let items = if fieldIdx == 6 then tf.tfSpec.bScriptWits else tf.tfSpec.bRedeemers
      fBytes = tf.tfFields !! fromInteger fieldIdx
      hdrLen = BS.length (arrayHeader (length items))
      off = hdrLen + sum (BS.length . encItem <$> take nextIdx items)
   in walkCheckpoint tf.tfTxId fieldIdx (toInteger (BS.length fBytes)) (toInteger (length items)) (toInteger nextIdx) (toInteger off)

contEdit :: ByteString -> (Integer -> Integer -> Data) -> ((Integer, Integer) -> (Integer, Integer)) -> Tx -> Data
contEdit targetH mk edit tx =
  let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress targetH) tx)
   in mk i o

stagedStateD :: Data -> ByteString -> ByteString -> Data -> Data
stagedStateD subj wsHash sih phase = Constr 0 [subj, B wsHash, B sih, phase]

decisionStateD :: Data -> ByteString -> Bool -> Bool -> Data
decisionStateD subj sih cNonNat hasRed = Constr 0 [subj, B sih, boolD cNonNat, boolD hasRed]

-- 1. step_01.main -------------------------------------------------------------

step01Cases :: [Case]
step01Cases =
  let hdr = headerDataFor txPhasRoot 1 emptyRoot 0 10 44 155_381
      boundAcc = Constr 0 [acceptedSubject txWithPlutus.tfTxId, B txWithPlutus.tfWitnessSetHash]
      (txDirect, inclDirect) = acceptedBlockTx cat4 hdr txWithPlutus txPhasRoot none boundAcc
      (txChunk, inclChunk) = acceptedChunkedBlockTx cat4 hdr txWithPlutus txPhasRoot none boundAcc
      name = threadNameFor cat4 hdr
      recForcedTx =
        emptyTx
          { inputs = [threadIn name (stepDatum none)]
          , outputs = [nextOut nextHash name (stepDatum (some (Constr 1 [])))]
          , signatories = [prover]
          }
      bindRed c = Constr 1 [Constr 0 [c]]
      recRed tx = Constr 1 [Constr 1 [I (inputAt tx), I 0]]
      continueSkeleton =
        continueCases "step_01" (step1Params threadCs) threadCs name txDirect (acceptedContinueRed txWithPlutus txPhasRoot (\a -> Constr 1 [a]))
   in [ spend (step1Params threadCs) "BindAccepted (direct phas)" Accept txDirect (bindRed inclDirect)
      , spend (step1Params threadCs) "BindAccepted (published-chunk)" Accept txChunk (bindRed inclChunk)
      , spend (step1Params threadCs) "RecordForced (None -> PendingForced)" Accept recForcedTx (recRed recForcedTx)
      , spend (step1Params threadCs) "RecordForced with prior Some state refused" Reject recForcedTx {inputs = [threadIn name (stepDatum (some (I 1)))]} (recRed recForcedTx)
      ]
        <> cancelCases step1Params name none
        <> continueSkeleton

-- 2. step_02.main -------------------------------------------------------------

step02Params :: CurrencySymbol -> [Data]
step02Params thread = [B nextHash, B (symbolBytes thread)]

step02Cases :: [Case]
step02Cases =
  let (fRootR, fMemR) = forcedMembership forcedKey (forcedLeaf txNativeOnly (Just sihMissingReason))
      (fRootWrongR, fMemWrongR) = forcedMembership forcedKey (forcedLeaf txNativeOnly (Just (Constr 5 [])))
      (fRootV, fMemV) = forcedMembership forcedKey (forcedLeaf txWithPlutus Nothing)
      hdrR = headerDataFor emptyRoot 0 fRootR 1 10 44 155_381
      hdrWrongR = headerDataFor emptyRoot 0 fRootWrongR 1 10 44 155_381
      hdrV = headerDataFor emptyRoot 0 fRootV 1 10 44 155_381
      nameR = threadNameFor cat4 hdrR
      subjAcc = acceptedSubject txWithPlutus.tfTxId
      inAcc = Constr 0 [subjAcc, B txWithPlutus.tfWitnessSetHash]
      outAcc = Constr 0 [subjAcc, B txWithPlutus.tfWitnessSetHash]
      outForR = Constr 0 [forcedSubject txNativeOnly.tfTxId forcedKeyBytes (Just sihMissingReason), B txNativeOnly.tfWitnessSetHash]
      outForV = Constr 0 [forcedSubject txWithPlutus.tfTxId forcedKeyBytes Nothing, B txWithPlutus.tfWitnessSetHash]
      mkTx n inS outS =
        emptyTx
          { inputs = [threadIn n (stepDatum (some inS))]
          , outputs = [nextOut nextHash n (stepDatum (some outS))]
          , signatories = [prover]
          }
      mkRed h mOpt tx = Constr 1 [Constr 0 [I (inputAt tx), I 0, h, mOpt]]
      txAcc = mkTx nameR inAcc outAcc
      txForR = mkTx nameR (Constr 1 []) outForR
      txForWrongR = mkTx (threadNameFor cat4 hdrWrongR) (Constr 1 []) outForR
      txForV = mkTx (threadNameFor cat4 hdrV) (Constr 1 []) outForV
   in [ spend (step02Params threadCs) "BoundAccepted pass-through" Accept txAcc (mkRed hdrR none txAcc)
      , spend (step02Params threadCs) "BoundAccepted with Some forced_membership refused" Reject txAcc (mkRed hdrR (some fMemR) txAcc)
      , spend (step02Params threadCs) "PendingForced wrongful rejection (ScriptIntegrityHashMissing)" Accept txForR (mkRed hdrR (some fMemR) txForR)
      , spend (step02Params threadCs) "PendingForced wrongful acceptance (ForcedTxValid)" Accept txForV (mkRed hdrV (some fMemV) txForV)
      , spend (step02Params threadCs) "PendingForced wrong rejection reason refused" Reject txForWrongR (mkRed hdrWrongR (some fMemWrongR) txForWrongR)
      , spend (step02Params threadCs) "PendingForced with None forced_membership refused" Reject txForR (mkRed hdrR none txForR)
      ]
        <> cancelCases step02Params nameR (some inAcc)
        <> continueCases "step_02" (step02Params threadCs) threadCs nameR txAcc (contEdit nextHash (\i o -> Constr 1 [Constr 0 [I i, I o, hdrR, none]]))

-- 3. step_03.main -------------------------------------------------------------

step03Params :: CurrencySymbol -> [Data]
step03Params thread = [B terminalHash, B scriptGrammarHash, B (symbolBytes thread), B fpPolicy]

step03Cases :: [Case]
step03Cases =
  let name = BS.pack cat4 <> hash28 0x56
      subjOf tf = acceptedSubject tf.tfTxId
      inSt tf = Constr 0 [subjOf tf, B tf.tfWitnessSetHash]
      mkDirectTx tf cNonNat hasRed =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (inSt tf)))]
          , outputs = [nextOut terminalHash name (stepDatum (some (decisionStateD (subjOf tf) tf.tfSpec.bScriptIntegrityHash cNonNat hasRed)))]
          , signatories = [prover]
          }
      directRed tf tx =
        Constr 1 [Constr 0 [I (inputAt tx), I 0, B tf.tfCompactNormal, tf.tfWitnessSetData, inlineC (tf.tfFields !! 6), inlineC (tf.tfFields !! 8)]]
      txPlutus = mkDirectTx txWithPlutus True True
      txMid = mkDirectTx txWithMidgard True False
      txNat = mkDirectTx txNativeOnly False False
      txRedOnly = mkDirectTx txWithRedOnly False True
      txNonEmpty = mkDirectTx txWithNonEmptySih True True
      txShort = mkDirectTx txMalformedAfterPlutus True False
      txOver64 = mkDirectTx tx65Scripts False False
      -- StartStaged on txWithPlutus (2 scripts, budget 1 -> next=1) and tx65Scripts (budget 32 -> next=32)
      cp1 = gramCpFor txWithPlutus 6 1
      cp32 = gramCpFor tx65Scripts 6 32
      mkStagedTx tf cp =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (inSt tf)))]
          , outputs = [nextOut scriptGrammarHash name (stepDatum (some (stagedStateD (subjOf tf) tf.tfWitnessSetHash tf.tfSpec.bScriptIntegrityHash (Constr 0 [B (grammarDigest cp)]))))]
          , signatories = [prover]
          }
      stagedRed tf bud tx =
        Constr 1 [Constr 1 [I (inputAt tx), I 0, witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (inlineC (tf.tfFields !! 6)), I bud]]
      txStaged1 = mkStagedTx txWithPlutus cp1
      txStaged32 = mkStagedTx tx65Scripts cp32
      -- Arm 2: DirectNonEmptyHash (1-tx Direction B short-circuit without opening fields 6 or 8)
      forSubjOf tf = forcedSubject tf.tfTxId forcedKeyBytes (Just sihMissingReason)
      mkShortTx subj wsHash tf =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (Constr 0 [subj, B wsHash])))]
          , outputs = [nextOut terminalHash name (stepDatum (some (decisionStateD subj tf.tfSpec.bScriptIntegrityHash False False)))]
          , signatories = [prover]
          }
      shortRed compact tx = Constr 1 [Constr 2 [I (inputAt tx), I 0, B compact]]
      txShortOk = mkShortTx (forSubjOf txWithNonEmptySih) txWithNonEmptySih.tfWitnessSetHash txWithNonEmptySih
      txShortEmptySih = mkShortTx (forSubjOf txWithPlutus) txWithPlutus.tfWitnessSetHash txWithPlutus
      txShortDirA = mkShortTx (subjOf txWithNonEmptySih) txWithNonEmptySih.tfWitnessSetHash txWithNonEmptySih
      txShortBadWs = mkShortTx (forSubjOf txWithNonEmptySih) (bytes 32 0xee) txWithNonEmptySih
   in [ spend (step03Params threadCs) "Direct: PlutusV3 + redeemer -> DecisionStateV1" Accept txPlutus (directRed txWithPlutus txPlutus)
      , spend (step03Params threadCs) "Direct: MidgardV1 without redeemers" Accept txMid (directRed txWithMidgard txMid)
      , spend (step03Params threadCs) "Direct: native scripts only, no redeemers" Accept txNat (directRed txNativeOnly txNat)
      , spend (step03Params threadCs) "Direct: empty scripts, redeemer present" Accept txRedOnly (directRed txWithRedOnly txRedOnly)
      , spend (step03Params threadCs) "Direct: non-empty script_integrity_hash preserved" Accept txNonEmpty (directRed txWithNonEmptySih txNonEmpty)
      , spend (step03Params threadCs) "Direct: short-circuits on first non-native script before malformed item" Accept txShort (directRed txMalformedAfterPlutus txShort)
      , spend (step03Params threadCs) "Direct: 65 scripts (> direct_field_item_limit) refused" Reject txOver64 (directRed tx65Scripts txOver64)
      , spend (step03Params threadCs) "StartStaged: budget 1 on 2 scripts -> script_grammar" Accept txStaged1 (stagedRed txWithPlutus 1 txStaged1)
      , spend (step03Params threadCs) "StartStaged: budget 32 on 65 scripts -> script_grammar" Accept txStaged32 (stagedRed tx65Scripts 32 txStaged32)
      , spend (step03Params threadCs) "StartStaged: budget 0 refused" Reject txStaged1 (stagedRed txWithPlutus 0 txStaged1)
      , spend (step03Params threadCs) "StartStaged: budget 33 (> 32) refused" Reject txStaged32 (stagedRed tx65Scripts 33 txStaged32)
      , spend (step03Params threadCs) "DirectNonEmptyHash: Direction B non-empty sih -> step_04 without opening fields 6/8" Accept txShortOk (shortRed txWithNonEmptySih.tfCompactForced txShortOk)
      , spend (step03Params threadCs) "DirectNonEmptyHash: empty sih refused" Reject txShortEmptySih (shortRed txWithPlutus.tfCompactForced txShortEmptySih)
      , spend (step03Params threadCs) "DirectNonEmptyHash: Direction A refused" Reject txShortDirA (shortRed txWithNonEmptySih.tfCompactNormal txShortDirA)
      , spend (step03Params threadCs) "DirectNonEmptyHash: mismatched witness_set_hash refused" Reject txShortBadWs (shortRed txWithNonEmptySih.tfCompactForced txShortBadWs)
      ]
        <> cancelCases step03Params name (some (inSt txWithPlutus))
        <> continueCases "step_03" (step03Params threadCs) threadCs name txPlutus (contEdit terminalHash (\i o -> Constr 1 [Constr 0 [I i, I o, B txWithPlutus.tfCompactNormal, txWithPlutus.tfWitnessSetData, inlineC (txWithPlutus.tfFields !! 6), inlineC (txWithPlutus.tfFields !! 8)]]))

-- 4. script_grammar.main ------------------------------------------------------

scriptGrammarParams :: CurrencySymbol -> [Data]
scriptGrammarParams thread = [B scriptScanHash, B (symbolBytes thread), B fpPolicy]

scriptGrammarCases :: [Case]
scriptGrammarCases =
  let name = BS.pack cat4 <> hash28 0x57
      subj = acceptedSubject txWithPlutus.tfTxId
      cp1 = gramCpFor txWithPlutus 6 1
      cp2 = gramCpFor txWithPlutus 6 2
      wCp1 = walkCpFor txWithPlutus 6 1
      wCp2 = walkCpFor txWithPlutus 6 2
      op6 = witnessOpening txWithPlutus.tfCompactNormal txWithPlutus.tfWitnessSetData (inlineC (txWithPlutus.tfFields !! 6))
      stIn cp = stagedStateD subj txWithPlutus.tfWitnessSetHash emptySih (Constr 0 [B (grammarDigest cp)])
      resTx =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (stIn cp1)))]
          , outputs = [nextOut ownScript name (stepDatum (some (stIn cp2)))]
          , signatories = [prover]
          }
      scan1Tx =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (stIn cp2)))]
          , outputs = [nextOut scriptScanHash name (stepDatum (some (stagedStateD subj txWithPlutus.tfWitnessSetHash emptySih (Constr 1 [B (walkDigest wCp1), boolD False]))))]
          , signatories = [prover]
          }
      scan2Tx =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (stIn cp2)))]
          , outputs = [nextOut scriptScanHash name (stepDatum (some (stagedStateD subj txWithPlutus.tfWitnessSetHash emptySih (Constr 1 [B (walkDigest wCp2), boolD True]))))]
          , signatories = [prover]
          }
      resRed cp bud tx = Constr 1 [Constr 0 [I (inputAt tx), I 0, op6, B cp, I bud]]
      startScanRed cp bud tx = Constr 1 [Constr 1 [I (inputAt tx), I 0, op6, B cp, I bud]]
   in [ spend (scriptGrammarParams threadCs) "Resume: 1 -> 2 (complete grammar) loops to ownScript" Accept resTx (resRed cp1 1 resTx)
      , spend (scriptGrammarParams threadCs) "Resume: already-complete grammar refused" Reject resTx {inputs = [threadIn name (stepDatum (some (stIn cp2)))]} (resRed cp2 1 resTx)
      , spend (scriptGrammarParams threadCs) "StartScan: budget 1 scans native item 0 (found=False)" Accept scan1Tx (startScanRed cp2 1 scan1Tx)
      , spend (scriptGrammarParams threadCs) "StartScan: budget 2 scans both items (found=True)" Accept scan2Tx (startScanRed cp2 2 scan2Tx)
      , spend (scriptGrammarParams threadCs) "StartScan: incomplete grammar checkpoint refused" Reject scan1Tx {inputs = [threadIn name (stepDatum (some (stIn cp1)))]} (startScanRed cp1 1 scan1Tx)
      , spend (scriptGrammarParams threadCs) "StartScan: budget 0 refused" Reject scan1Tx (startScanRed cp2 0 scan1Tx)
      ]
        <> cancelCases scriptGrammarParams name (some (stIn cp1))
        <> continueCases "script_grammar" (scriptGrammarParams threadCs) threadCs name scan2Tx (contEdit scriptScanHash (\i o -> Constr 1 [Constr 1 [I i, I o, op6, B cp2, I 2]]))

-- 5. script_scan.main ---------------------------------------------------------

scriptScanParams :: CurrencySymbol -> [Data]
scriptScanParams thread = [B redeemerGrammarHash, B (symbolBytes thread), B fpPolicy]

scriptScanCases :: [Case]
scriptScanCases =
  let name = BS.pack cat4 <> hash28 0x58
      subj = acceptedSubject txWithPlutus.tfTxId
      wCp0 = walkCpFor txWithPlutus 6 0
      wCp1 = walkCpFor txWithPlutus 6 1
      wCp2 = walkCpFor txWithPlutus 6 2
      op6 = witnessOpening txWithPlutus.tfCompactNormal txWithPlutus.tfWitnessSetData (inlineC (txWithPlutus.tfFields !! 6))
      op6Raw = witnessOpening txWithPlutus.tfCompactNormal txWithPlutus.tfWitnessSetData (rawC 0)
      rawRef6 = rawIn 0 (B (txWithPlutus.tfFields !! 6))
      stScan cp f = stagedStateD subj txWithPlutus.tfWitnessSetHash emptySih (Constr 1 [B (walkDigest cp), boolD f])
      stDone f = stagedStateD subj txWithPlutus.tfWitnessSetHash emptySih (Constr 2 [boolD f])
      step1Tx =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (stScan wCp0 False)))]
          , outputs = [nextOut ownScript name (stepDatum (some (stScan wCp1 False)))]
          , signatories = [prover]
          }
      finishTx =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (stScan wCp1 False)))]
          , outputs = [nextOut redeemerGrammarHash name (stepDatum (some (stDone True)))]
          , signatories = [prover]
          }
      finishRawTx = finishTx {referenceInputs = [rawRef6]}
      alreadyDoneTx =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (stScan wCp2 True)))]
          , outputs = [nextOut redeemerGrammarHash name (stepDatum (some (stDone True)))]
          , signatories = [prover]
          }
      mkRed op cp bud tx = Constr 1 [Constr 0 [I (inputAt tx), I 0, op, B cp, I bud]]
   in [ spend (scriptScanParams threadCs) "partial batch (0 -> 1) loops to ownScript" Accept step1Tx (mkRed op6 wCp0 1 step1Tx)
      , spend (scriptScanParams threadCs) "completing batch (1 -> 2, PlutusV3) -> redeemer_grammar" Accept finishTx (mkRed op6 wCp1 1 finishTx)
      , spend (scriptScanParams threadCs) "completing batch via tier-2 RawUtxo" Accept finishRawTx (mkRed op6Raw wCp1 1 finishRawTx)
      , spend (scriptScanParams threadCs) "closing already-complete walk (2 -> 2) -> redeemer_grammar" Accept alreadyDoneTx (mkRed op6 wCp2 1 alreadyDoneTx)
      , spend (scriptScanParams threadCs) "budget 33 refused" Reject finishTx (mkRed op6 wCp1 33 finishTx)
      ]
        <> cancelCases scriptScanParams name (some (stScan wCp1 False))
        <> continueCases "script_scan" (scriptScanParams threadCs) threadCs name finishTx (contEdit redeemerGrammarHash (\i o -> Constr 1 [Constr 0 [I i, I o, op6, B wCp1, I 1]]))

-- 6. redeemer_grammar.main ----------------------------------------------------

redeemerGrammarParams :: CurrencySymbol -> [Data]
redeemerGrammarParams thread = [B terminalHash, B (symbolBytes thread), B fpPolicy]

redeemerGrammarCases :: [Case]
redeemerGrammarCases =
  let name = BS.pack cat4 <> hash28 0x59
      subj = acceptedSubject txWithPlutus.tfTxId
      rCp0 = gramCpFor txWithPlutus 8 0
      rCp1 = gramCpFor txWithPlutus 8 1
      op8 = witnessOpening txWithPlutus.tfCompactNormal txWithPlutus.tfWitnessSetData (inlineC (txWithPlutus.tfFields !! 8))
      stComp = stagedStateD subj txWithPlutus.tfWitnessSetHash emptySih (Constr 2 [boolD True])
      stGram cp = stagedStateD subj txWithPlutus.tfWitnessSetHash emptySih (Constr 3 [B (grammarDigest cp), boolD True])
      startTx =
        emptyTx
          { inputs = [threadIn name (stepDatum (some stComp))]
          , outputs = [nextOut ownScript name (stepDatum (some (stGram rCp1)))]
          , signatories = [prover]
          }
      resumeTx =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (stGram rCp0)))]
          , outputs = [nextOut ownScript name (stepDatum (some (stGram rCp1)))]
          , signatories = [prover]
          }
      finishTx =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (stGram rCp1)))]
          , outputs = [nextOut terminalHash name (stepDatum (some (decisionStateD subj emptySih True True)))]
          , signatories = [prover]
          }
      -- Empty redeemers (txNativeOnly) -> has_redeemers = False
      subjNat = acceptedSubject txNativeOnly.tfTxId
      rCpEmpty = gramCpFor txNativeOnly 8 0
      op8Empty = witnessOpening txNativeOnly.tfCompactNormal txNativeOnly.tfWitnessSetData (inlineC (txNativeOnly.tfFields !! 8))
      finishEmptyTx =
        emptyTx
          { inputs = [threadIn name (stepDatum (some (stagedStateD subjNat txNativeOnly.tfWitnessSetHash emptySih (Constr 3 [B (grammarDigest rCpEmpty), boolD False]))))]
          , outputs = [nextOut terminalHash name (stepDatum (some (decisionStateD subjNat emptySih False False)))]
          , signatories = [prover]
          }
      startRed bud tx = Constr 1 [Constr 0 [I (inputAt tx), I 0, op8, I bud]]
      resRed cp bud tx = Constr 1 [Constr 1 [I (inputAt tx), I 0, op8, B cp, I bud]]
      finRed op cp tx = Constr 1 [Constr 2 [I (inputAt tx), I 0, op, B cp]]
   in [ spend (redeemerGrammarParams threadCs) "Start: ScriptComplete -> RedeemerGrammar (budget 1)" Accept startTx (startRed 1 startTx)
      , spend (redeemerGrammarParams threadCs) "Resume: 0 -> 1 loops to ownScript" Accept resumeTx (resRed rCp0 1 resumeTx)
      , spend (redeemerGrammarParams threadCs) "Resume: already-complete grammar refused" Reject resumeTx {inputs = [threadIn name (stepDatum (some (stGram rCp1)))]} (resRed rCp1 1 resumeTx)
      , spend (redeemerGrammarParams threadCs) "Finish: non-empty redeemers -> DecisionStateV1(has_redeemers=True)" Accept finishTx (finRed op8 rCp1 finishTx)
      , spend (redeemerGrammarParams threadCs) "Finish: empty redeemers -> DecisionStateV1(has_redeemers=False)" Accept finishEmptyTx (finRed op8Empty rCpEmpty finishEmptyTx)
      , spend (redeemerGrammarParams threadCs) "Finish: incomplete grammar refused" Reject finishTx {inputs = [threadIn name (stepDatum (some (stGram rCp0)))]} (finRed op8 rCp0 finishTx)
      ]
        <> cancelCases redeemerGrammarParams name (some (stGram rCp1))
        <> continueCases "redeemer_grammar" (redeemerGrammarParams threadCs) threadCs name finishTx (contEdit terminalHash (\i o -> Constr 1 [Constr 2 [I i, I o, op8, B rCp1]]))

-- 7. step_04.main -------------------------------------------------------------

step04Params :: Roles -> [Data]
step04Params r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy)]

step04Cases :: [Case]
step04Cases =
  let name = BS.pack cat4 <> hash28 0x5a
      params = step04Params roles
      subjAcc = acceptedSubject txWithPlutus.tfTxId
      subjForRej = forcedSubject txNativeOnly.tfTxId forcedKeyBytes (Just sihMissingReason)
      mkRed tx = Constr 1 [Constr 0 [I (inputAt tx), I (outputAtAddr roles.proofAddress tx), I (redeemerAt tx (Minting roles.proofPolicy))]]
      run label expect st =
        let tx = finalizeBaseTx name (some st) []
         in spend params label expect tx (mkRed tx)
   in [ run "accepted: Plutus script + empty sih -> fault holds, finalizes" Accept (decisionStateD subjAcc emptySih True False)
      , run "accepted: redeemers + empty sih -> fault holds, finalizes" Accept (decisionStateD subjAcc emptySih False True)
      , run "accepted: native only + no redeemers + empty sih -> no fault, refused" Reject (decisionStateD subjAcc emptySih False False)
      , run "accepted: Plutus script + non-empty sih -> no fault, refused" Reject (decisionStateD subjAcc nonEmptySih True True)
      , run "accepted: short 31-byte sih refused" Reject (decisionStateD subjAcc (bytes 31 0x00) True False)
      , run "forced rejection: native only + no redeemers -> contradicts and finalizes" Accept (decisionStateD subjForRej emptySih False False)
      , run "forced rejection: Plutus script + non-empty sih -> contradicts and finalizes" Accept (decisionStateD subjForRej nonEmptySih True True)
      , run "forced rejection: genuine fault (Plutus + empty sih) refused" Reject (decisionStateD subjForRej emptySih True False)
      ]
        <> finalizeChecks params name (some (decisionStateD subjAcc emptySih True False)) [] (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
        <> cancelCases (\t -> step04Params roles {threadPolicy = t}) name (some (decisionStateD subjAcc emptySih True False))

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "script_integrity_hash_missing (P047)"
    [ diff "fraud_proofs/script_integrity_hash_missing/step_01.main" step01Cases (purposeCases (step1Params threadCs))
    , diff "fraud_proofs/script_integrity_hash_missing/step_02.main" step02Cases (purposeCases (step02Params threadCs))
    , diff "fraud_proofs/script_integrity_hash_missing/step_03.main" step03Cases (purposeCases (step03Params threadCs))
    , diff "fraud_proofs/script_integrity_hash_missing/script_grammar.main" scriptGrammarCases (purposeCases (scriptGrammarParams threadCs))
    , diff "fraud_proofs/script_integrity_hash_missing/script_scan.main" scriptScanCases (purposeCases (scriptScanParams threadCs))
    , diff "fraud_proofs/script_integrity_hash_missing/redeemer_grammar.main" redeemerGrammarCases (purposeCases (redeemerGrammarParams threadCs))
    , diff "fraud_proofs/script_integrity_hash_missing/step_04.main" step04Cases (purposeCases (step04Params roles))
    ]
  where
    diff title spCases elCases =
      testGroup
        (show title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") elCases
        ]
