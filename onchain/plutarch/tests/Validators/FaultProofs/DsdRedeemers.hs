{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for the @direct_script_derivation@ redeemer-scan
families against the Aiken build:

* P037 @unused_redeemer@: @family_entry.main@, @redeemer_grammar.main@,
  @redeemer_scan.main@
* P038 @missing_redeemer@: @family_entry.main@, @step_02.main@,
  @step_03.main@, @step_04.main@
-}
module Validators.FaultProofs.DsdRedeemers (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  arrayHeader,
  be,
  blake,
  bs,
  certIn,
  certifiedC,
  encItem,
  fieldOf,
  grammarCheckpoint,
  grammarDigest,
  inlineC,
  rawC,
  rawIn,
  split,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.FaultProof.MissingRedeemer (redeemerMissingReasonTag)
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
  purposeCases,
  refAt,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture

-- Protocol identities & wire helpers ------------------------------------------

unusedCat4, missingCat4 :: [Word8]
unusedCat4 = [0, 0, 0, 0x3b]
missingCat4 = [0, 0, 0, 0x3c]

grammarStepHash, claimStartHash, purposeSelectHash, otherHash :: ByteString
grammarStepHash = hash28 0x51
claimStartHash = hash28 0x52
purposeSelectHash = hash28 0x56
otherHash = hash28 0x57

scriptHashA, scriptHashB :: ByteString
scriptHashA = hash28 0x31
scriptHashB = hash28 0x32

rootA :: ByteString
rootA = bytes 32 0x44

-- | Minimal canonical CBOR unsigned integer.
cborUint :: Integer -> ByteString
cborUint n
  | n < 0 = error "cborUint negative"
  | n < 24 = BS.singleton (fromInteger n)
  | n < 256 = BS.pack [0x18, fromInteger n]
  | n < 65_536 = "\x19" <> be 2 n
  | n < 4_294_967_296 = "\x1a" <> be 4 n
  | otherwise = "\x1b" <> be 8 n

-- | Canonical @MidgardRedeemerWitness@ item: @[tag, index, h'00', [1, 2]]@.
redeemerItem :: Integer -> Integer -> ByteString
redeemerItem tag idx = "\x84" <> cborUint tag <> cborUint idx <> "\x41\x00\x82\x01\x02"

-- | Long canonical redeemer witness (> 19 bytes total) to exercise the 19-byte prefix cap.
longRedeemerItem :: Integer -> Integer -> ByteString
longRedeemerItem tag idx = "\x84" <> cborUint tag <> cborUint idx <> "\x58\x1e" <> bs 30 0xab <> "\x82\x01\x02"

-- | Oversized canonical redeemer witness (> 15,148 bytes) for tier-3 certified chunked carriage.
chunkedRedeemerItem :: Integer -> Integer -> ByteString
chunkedRedeemerItem tag idx = "\x84" <> cborUint tag <> cborUint idx <> "\x59" <> be 2 16_000 <> bs 16_000 0x42 <> "\x82\x01\x02"

-- | Independent Haskell checkpoint builders matching §10.3.
fieldOffsets :: [ByteString] -> [Integer]
fieldOffsets items =
  let hdrLen = toInteger (BS.length (arrayHeader (length items)))
   in scanl (\acc item -> acc + toInteger (BS.length (encItem item))) hdrLen items

grammarCpAt :: ByteString -> Integer -> [ByteString] -> Int -> ByteString
grammarCpAt tid fi items idx =
  let raw = fieldOf items
      offs = fieldOffsets items
   in grammarCheckpoint tid fi (blake raw) (toInteger (BS.length raw)) (toInteger (length items)) (toInteger idx) (offs !! idx)

walkCpAt :: ByteString -> Integer -> [ByteString] -> Int -> ByteString
walkCpAt tid fi items idx =
  let raw = fieldOf items
      offs = fieldOffsets items
   in walkCheckpoint tid fi (toInteger (BS.length raw)) (toInteger (length items)) (toInteger idx) (offs !! idx)

-- | Tier-3 certificate datum & reference inputs for a 'TxFixture' field.
-- Uses @refAt 0x45 n@ for chunk UTxOs so they never collide with 'ownRef' (@0x44 #1@).
fixtureChunkedRefs :: TxFixture -> Integer -> ([TxInInfo], Data)
fixtureChunkedRefs tf fi =
  let preimage = tf.tfFields !! fromInteger fi
      parts = split preimage
      chunkOut c = TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin (bytes 28 0x66)))) Nothing) (adaValue 2_000_000) (inline (B c)) Nothing
      chunks = [TxInInfo (refAt 0x45 n) (chunkOut c) | (n, c) <- zip [0 ..] parts]
      datum =
        Constr
          0
          [ B (bytes 28 0x66)
          , B tf.tfTxId
          , I fi
          , B (blake preimage)
          , I (toInteger (BS.length preimage))
          , List (B . blake <$> parts)
          ]
   in (certIn 1 datum : chunks, certifiedC 0 [1 .. toInteger (length chunks)])

-- Wire constructors matching Aiken types --------------------------------------

boundV1D :: Data -> ByteString -> Bool -> ByteString -> Data
boundV1D subj compact netMismatch preRoot =
  Constr 0 [subj, B compact, Constr 0 [boolD netMismatch], B preRoot]

sourceIndexD :: ByteString -> Integer -> Data
sourceIndexD r n = Constr 0 [B r, I n]

boundIndexD :: Data -> Data -> Data
boundIndexD b idx = Constr 0 [b, idx]

cursorD :: Data -> Integer -> Integer -> ByteString -> Data
cursorD b fieldIdx phaseTag cpHash = Constr 0 [b, I fieldIdx, Constr phaseTag [], B cpHash]

walkStateD :: Data -> Integer -> Integer -> Integer -> Data -> Bool -> Bool -> Bool -> Data
walkStateD bi rIdx pTag pIdx cur rep rch comp =
  Constr 0 [bi, I rIdx, I pTag, I pIdx, cur, boolD rep, boolD rch, boolD comp]

coordD :: Integer -> Integer -> Data
coordD k i = Constr 0 [I k, I i]

purposeV1D :: Data -> ByteString -> Data
purposeV1D coord sh = Constr 0 [coord, B sh, B sh]

sourceV1D :: Integer -> ByteString -> Data
sourceV1D lang sh = Constr 0 [I 6, I 0, B "\x00", I lang, B sh, I 8, B rootA]

selectionV1D :: Data -> Data -> Data -> Data -> Data
selectionV1D b srcIdx coord purpOpt = Constr 0 [b, srcIdx, coord, purpOpt]

sourceSelectionV1D :: Data -> Data -> Data
sourceSelectionV1D sel srcOpt = Constr 0 [sel, srcOpt]

pointerStateD :: Data -> Data -> Bool -> Bool -> Data
pointerStateD cur coord found comp = Constr 0 [cur, coord, boolD found, boolD comp]

scanStateD :: Data -> Data -> Data
scanStateD auth ptrSt = Constr 0 [auth, ptrSt]

decisionV1D :: Data -> Bool -> Data
decisionV1D auth missing = Constr 0 [auth, boolD missing]

claimContextD :: Data -> Data -> Data -> Data
claimContextD bi obs target = Constr 0 [bi, obs, target]

leafPurposeTarget :: Data
leafPurposeTarget = Constr 0 []

redeemerPointerTarget :: Integer -> Data -> Data
redeemerPointerTarget rIdx coord = Constr 1 [I rIdx, coord]

finalStateD :: Data -> Data -> Data
finalStateD ctx claim = Constr 0 [ctx, claim]

redeemerRepeatedFact, redeemerOutOfRangeFact :: Data
redeemerRepeatedFact = Constr 7 []
redeemerOutOfRangeFact = Constr 8 []

rRedeemerMissing :: Integer -> Integer -> Data
rRedeemerMissing k i = Constr redeemerMissingReasonTag [I k, I i]

rScriptSourceMissing :: Integer -> Integer -> Data
rScriptSourceMissing k i = Constr 31 [I k, I i]

rUnusedRedeemer :: Integer -> Data
rUnusedRedeemer i = Constr 34 [I i]

-- | Build a single-input, single-output continuing thread transaction.
stepTx :: ByteString -> [TxInInfo] -> Data -> ByteString -> Data -> Tx
stepTx tName refs inSt target outSt =
  emptyTx
    { inputs = [threadIn tName (stepDatum (some inSt))]
    , referenceInputs = refs
    , outputs = [nextOut target tName (stepDatum (some outSt))]
    , signatories = [prover]
    }

diffScript :: Ledger -> Text -> [Case] -> [Case] -> TestTree
diffScript ledger title spendCases elseCases =
  testGroup
    (show title)
    [ differentialPort ledger (title <> ".spend") spendCases
    , differentialPort ledger (title <> ".else") elseCases
    ]

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "direct_script_derivation redeemer families (P037 + P038)"
    [ unusedRedeemerTests ledger
    , missingRedeemerTests ledger
    ]

-- =============================================================================
-- P037: unused_redeemer
-- =============================================================================

unusedRedeemerTests :: Ledger -> TestTree
unusedRedeemerTests ledger =
  testGroup
    "unused_redeemer (P037)"
    [ diffScript
        ledger
        "fraud_proofs/unused_redeemer/family_entry.main"
        unusedEntryCases
        (purposeCases (unusedEntryParams threadCs))
    , diffScript
        ledger
        "fraud_proofs/unused_redeemer/redeemer_grammar.main"
        unusedGrammarCases
        (purposeCases (unusedGrammarParams threadCs))
    , diffScript
        ledger
        "fraud_proofs/unused_redeemer/redeemer_scan.main"
        unusedScanCases
        (purposeCases (unusedScanParams threadCs))
    ]

-- P037.1: unused_redeemer/family_entry.main -----------------------------------

unusedEntryParams :: CurrencySymbol -> [Data]
unusedEntryParams thread = [B grammarStepHash, B (symbolBytes thread), B fpPolicy]

unusedEntryCases :: [Case]
unusedEntryCases =
  [ spend params "valid open: 1 redeemer (normal, inline)" Accept oneTx (entryRed 0 0 0 0 0 opOne)
  , spend params "valid open: empty field 8 (normal, inline)" Accept emptyTxCase (entryRed 0 0 0 0 0 opEmpty)
  , spend params "valid open: multi-redeemer (normal, raw ref carriage)" Accept rawRefTx (entryRed 0 0 1 6 2 opRaw)
  , spend params "valid open: forced source_kind=1 (chunked certified carriage)" Accept forcedCertTx (entryRed 0 0 0 3 0 opForcedCert)
  , spend params "valid open: negative redeemer_index & arbitrary pointer_tag recorded" Accept negIdxTx (entryRed 0 0 (-1) 9 7 opOne)
  , spend params "wrong next_step_hash (stay at ownScript) refused" Reject wrongNextOwnTx (entryRed 0 0 0 0 0 opOne)
  , spend params "wrong next_step_hash (otherHash) refused" Reject wrongNextOtherTx (entryRed 0 0 0 0 0 opOne)
  , spend params "tampered output redeemer_index refused" Reject badOutIdxTx (entryRed 0 0 0 0 0 opOne)
  , spend params "tampered output repeated=True refused" Reject badOutRepTx (entryRed 0 0 0 0 0 opOne)
  , spend params "tampered output reached=True refused" Reject badOutRchTx (entryRed 0 0 0 0 0 opOne)
  , spend params "tampered output complete=True refused" Reject badOutCompTx (entryRed 0 0 0 0 0 opOne)
  , spend params "tampered output cursor phase=Walking refused" Reject badOutPhaseTx (entryRed 0 0 0 0 0 opOne)
  , spend params "wrong witness_set_hash in opening refused" Reject oneTx (entryRed 0 0 0 0 0 opEmpty)
  , spend params "body opening (tag 0) under witness anchor refused" Reject oneTx (entryRed 0 0 0 0 0 (bodyOpening tfOne.tfCompactNormal (inlineC (tfOne.tfFields !! 8))))
  , spend params "non-Int redeemer_index (B) refused (O4)" Reject nonIntIdxTx (Constr 1 [Constr 0 [I 0, I 0, B "", I 0, I 0, opOne]])
  , spend params "non-Int pointer_tag (B) refused (O4)" Reject nonIntTagTx (Constr 1 [Constr 0 [I 0, I 0, I 0, B "", I 0, opOne]])
  , spend params "non-Int pointer_index (B) refused (O4)" Reject nonIntPtrIdxTx (Constr 1 [Constr 0 [I 0, I 0, I 0, I 0, B "", opOne]])
  , spend params "thread with None state refused" Reject (oneTx {inputs = [threadIn tName (stepDatum none)]}) (entryRed 0 0 0 0 0 opOne)
  , spend params "ShapeOnly: EntryArgsV1 extra trailing field" (ShapeOnly "only input_index, output_index, redeemer_index, pointer_tag, pointer_index and opening are read; trailing field is unread") oneTx (Constr 1 [Constr 0 [I 0, I 0, I 0, I 0, I 0, opOne, I 9]])
  , spend params "ShapeOnly: EntryArgsV1 wrong constructor tag" (ShapeOnly "one-constructor EntryArgsV1 record has no arm to select; all six fields are checked as before") oneTx (Constr 1 [Constr 1 [I 0, I 0, I 0, I 0, I 0, opOne]])
  ]
    <> continueCases "family_entry" params threadCs tName oneTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress grammarStepHash) tx) in entryRed i o 0 0 0 opOne)
    <> cancelCases unusedEntryParams tName (some biOne)
  where
    params = unusedEntryParams threadCs
    tName = BS.pack unusedCat4 <> bytes 28 0x11
    entryRed i o rIdx pTag pIdx op = Constr 1 [Constr 0 [I i, I o, I rIdx, I pTag, I pIdx, op]]
    srcIdx = sourceIndexD emptyRoot 0

    itemsOne = [redeemerItem 0 0]
    itemsTwo = [redeemerItem 0 0, redeemerItem 6 2]
    itemsChunked = [chunkedRedeemerItem 3 0]
    tfOne = mkTxFixture baseBody {bRedeemers = itemsOne}
    tfEmpty = mkTxFixture baseBody {bRedeemers = []}
    tfTwo = mkTxFixture baseBody {bRedeemers = itemsTwo}
    tfChunked = mkTxFixture baseBody {bRedeemers = itemsChunked}

    bOne = boundV1D (acceptedSubject tfOne.tfTxId) tfOne.tfCompactNormal False rootA
    bEmpty = boundV1D (acceptedSubject tfEmpty.tfTxId) tfEmpty.tfCompactNormal False rootA
    bTwo = boundV1D (acceptedSubject tfTwo.tfTxId) tfTwo.tfCompactNormal False rootA
    bForced = boundV1D (forcedSubject tfChunked.tfTxId "\x00" Nothing) tfChunked.tfCompactForced False rootA

    biOne = boundIndexD bOne srcIdx
    biEmpty = boundIndexD bEmpty srcIdx
    biTwo = boundIndexD bTwo srcIdx
    biForced = boundIndexD bForced srcIdx

    opOne = witnessOpening tfOne.tfCompactNormal tfOne.tfWitnessSetData (inlineC (tfOne.tfFields !! 8))
    opEmpty = witnessOpening tfEmpty.tfCompactNormal tfEmpty.tfWitnessSetData (inlineC (tfEmpty.tfFields !! 8))
    opRaw = witnessOpening tfTwo.tfCompactNormal tfTwo.tfWitnessSetData (rawC 0)
    (certRefs, certCarriage) = fixtureChunkedRefs tfChunked 8
    opForcedCert = witnessOpening tfChunked.tfCompactForced tfChunked.tfWitnessSetData certCarriage

    curOne = cursorD bOne 8 0 (grammarDigest (grammarCpAt tfOne.tfTxId 8 itemsOne 0))
    curEmpty = cursorD bEmpty 8 0 (grammarDigest (grammarCpAt tfEmpty.tfTxId 8 [] 0))
    curTwo = cursorD bTwo 8 0 (grammarDigest (grammarCpAt tfTwo.tfTxId 8 itemsTwo 0))
    curForced = cursorD bForced 8 0 (grammarDigest (grammarCpAt tfChunked.tfTxId 8 itemsChunked 0))

    wsOne = walkStateD biOne 0 0 0 curOne False False False
    wsEmpty = walkStateD biEmpty 0 0 0 curEmpty False False False
    wsTwo = walkStateD biTwo 1 6 2 curTwo False False False
    wsForced = walkStateD biForced 0 3 0 curForced False False False
    wsNeg = walkStateD biOne (-1) 9 7 curOne False False False

    oneTx = stepTx tName [] biOne grammarStepHash wsOne
    emptyTxCase = stepTx tName [] biEmpty grammarStepHash wsEmpty
    rawRefTx = stepTx tName [rawIn 0 (B (tfTwo.tfFields !! 8))] biTwo grammarStepHash wsTwo
    forcedCertTx = stepTx tName certRefs biForced grammarStepHash wsForced
    negIdxTx = stepTx tName [] biOne grammarStepHash wsNeg

    wrongNextOwnTx = stepTx tName [] biOne ownScript wsOne
    wrongNextOtherTx = stepTx tName [] biOne otherHash wsOne
    badOutIdxTx = stepTx tName [] biOne grammarStepHash (walkStateD biOne 1 0 0 curOne False False False)
    badOutRepTx = stepTx tName [] biOne grammarStepHash (walkStateD biOne 0 0 0 curOne True False False)
    badOutRchTx = stepTx tName [] biOne grammarStepHash (walkStateD biOne 0 0 0 curOne False True False)
    badOutCompTx = stepTx tName [] biOne grammarStepHash (walkStateD biOne 0 0 0 curOne False False True)
    badOutPhaseTx = stepTx tName [] biOne grammarStepHash (walkStateD biOne 0 0 0 (cursorD bOne 8 1 (grammarDigest (grammarCpAt tfOne.tfTxId 8 itemsOne 0))) False False False)
    nonIntIdxTx = stepTx tName [] biOne grammarStepHash (Constr 0 [biOne, B "", I 0, I 0, curOne, boolD False, boolD False, boolD False])
    nonIntTagTx = stepTx tName [] biOne grammarStepHash (Constr 0 [biOne, I 0, B "", I 0, curOne, boolD False, boolD False, boolD False])
    nonIntPtrIdxTx = stepTx tName [] biOne grammarStepHash (Constr 0 [biOne, I 0, I 0, B "", curOne, boolD False, boolD False, boolD False])

-- P037.2: unused_redeemer/redeemer_grammar.main -------------------------------

unusedGrammarParams :: CurrencySymbol -> [Data]
unusedGrammarParams thread = [B scanHash, B (symbolBytes thread), B fpPolicy]

unusedGrammarCases :: [Case]
unusedGrammarCases =
  [ spend params "complete single-batch (non-empty) -> redeemer_scan (complete=False)" Accept compTwoTx (progRed 0 0 opTwo cpTwo0 16)
  , spend params "complete single-batch (empty field 8) -> redeemer_scan (complete=True)" Accept compEmptyTx (progRed 0 0 opEmpty cpEmpty0 1)
  , spend params "partial batch (budget=1 on 2 items) -> loops to ownScript (Certifying)" Accept partStep1Tx (progRed 0 0 opTwo cpTwo0 1)
  , spend params "second batch (budget=1 on remaining 1 item) -> redeemer_scan (Walking)" Accept partStep2Tx (progRed 0 0 opTwo cpTwo1 1)
  , spend params "complete single-batch with chunked certified carriage -> redeemer_scan" Accept compCertTx (progRed 0 0 opChunkCert cpChunk0 16)
  , spend params "complete batch routed to ownScript refused" Reject compWrongOwnTx (progRed 0 0 opTwo cpTwo0 16)
  , spend params "partial batch routed to redeemer_scan refused" Reject partWrongScanTx (progRed 0 0 opTwo cpTwo0 1)
  , spend params "budget = 0 refused" Reject partStep1Tx (progRed 0 0 opTwo cpTwo0 0)
  , spend params "budget = 17 (> scan_batch) refused" Reject compTwoTx (progRed 0 0 opTwo cpTwo0 17)
  , spend params "wrong checkpoint bytes (hash mismatch) refused" Reject compTwoTx (progRed 0 0 opTwo cpTwo1 16)
  , spend params "cursor with field_index /= 8 refused" Reject badFieldIdxTx (progRed 0 0 opTwo cpTwo0 16)
  , spend params "cursor already in Walking phase refused" Reject badPhaseTx (progRed 0 0 opTwo cpTwo0 16)
  , spend params "checkpoint naming field 6 refused on completion" Reject badCpFieldTx (progRed 0 0 opTwo cpField6 16)
  , spend params "empty field with complete=False output refused" Reject emptyWrongCompTx (progRed 0 0 opEmpty cpEmpty0 1)
  , spend params "ShapeOnly: ProgressArgsV1 extra trailing field" (ShapeOnly "only input_index, output_index, opening, checkpoint_bytes and budget are read; trailing field is unread") compTwoTx (Constr 1 [Constr 0 [I 0, I 0, opTwo, B cpTwo0, I 16, I 9]])
  , spend params "ShapeOnly: ProgressArgsV1 wrong constructor tag" (ShapeOnly "one-constructor ProgressArgsV1 record has no arm to select; all five fields are checked as before") compTwoTx (Constr 1 [Constr 1 [I 0, I 0, opTwo, B cpTwo0, I 16]])
  ]
    <> continueCases "redeemer_grammar" params threadCs tName compTwoTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress scanHash) tx) in progRed i o opTwo cpTwo0 16)
    <> cancelCases unusedGrammarParams tName (some stTwo0)
  where
    params = unusedGrammarParams threadCs
    tName = BS.pack unusedCat4 <> bytes 28 0x12
    progRed i o op cp bgt = Constr 1 [Constr 0 [I i, I o, op, B cp, I bgt]]
    srcIdx = sourceIndexD emptyRoot 0

    itemsTwo = [redeemerItem 0 0, redeemerItem 1 1]
    itemsChunk = [chunkedRedeemerItem 0 0, redeemerItem 1 1]
    tfTwo = mkTxFixture baseBody {bRedeemers = itemsTwo}
    tfEmpty = mkTxFixture baseBody {bRedeemers = []}
    tfChunk = mkTxFixture baseBody {bRedeemers = itemsChunk}

    bTwo = boundV1D (acceptedSubject tfTwo.tfTxId) tfTwo.tfCompactNormal False rootA
    bEmpty = boundV1D (acceptedSubject tfEmpty.tfTxId) tfEmpty.tfCompactNormal False rootA
    bChunk = boundV1D (acceptedSubject tfChunk.tfTxId) tfChunk.tfCompactNormal False rootA
    biTwo = boundIndexD bTwo srcIdx
    biEmpty = boundIndexD bEmpty srcIdx
    biChunk = boundIndexD bChunk srcIdx

    opTwo = witnessOpening tfTwo.tfCompactNormal tfTwo.tfWitnessSetData (inlineC (tfTwo.tfFields !! 8))
    opEmpty = witnessOpening tfEmpty.tfCompactNormal tfEmpty.tfWitnessSetData (inlineC (tfEmpty.tfFields !! 8))
    (certRefs, certCarriage) = fixtureChunkedRefs tfChunk 8
    opChunkCert = witnessOpening tfChunk.tfCompactNormal tfChunk.tfWitnessSetData certCarriage

    cpTwo0 = grammarCpAt tfTwo.tfTxId 8 itemsTwo 0
    cpTwo1 = grammarCpAt tfTwo.tfTxId 8 itemsTwo 1
    cpEmpty0 = grammarCpAt tfEmpty.tfTxId 8 [] 0
    cpChunk0 = grammarCpAt tfChunk.tfTxId 8 itemsChunk 0
    cpField6 = grammarCpAt tfTwo.tfTxId 6 [] 0

    walkTwo0 = walkDigest (walkCpAt tfTwo.tfTxId 8 itemsTwo 0)
    walkEmpty0 = walkDigest (walkCpAt tfEmpty.tfTxId 8 [] 0)
    walkChunk0 = walkDigest (walkCpAt tfChunk.tfTxId 8 itemsChunk 0)

    stTwo0 = walkStateD biTwo 1 1 1 (cursorD bTwo 8 0 (grammarDigest cpTwo0)) False False False
    stTwo1 = walkStateD biTwo 1 1 1 (cursorD bTwo 8 0 (grammarDigest cpTwo1)) False False False
    stTwoDone = walkStateD biTwo 1 1 1 (cursorD bTwo 8 1 walkTwo0) False False False
    stEmpty0 = walkStateD biEmpty 0 0 0 (cursorD bEmpty 8 0 (grammarDigest cpEmpty0)) False False False
    stEmptyDone = walkStateD biEmpty 0 0 0 (cursorD bEmpty 8 1 walkEmpty0) False False True
    stChunk0 = walkStateD biChunk 1 1 1 (cursorD bChunk 8 0 (grammarDigest cpChunk0)) False False False
    stChunkDone = walkStateD biChunk 1 1 1 (cursorD bChunk 8 1 walkChunk0) False False False

    compTwoTx = stepTx tName [] stTwo0 scanHash stTwoDone
    compEmptyTx = stepTx tName [] stEmpty0 scanHash stEmptyDone
    partStep1Tx = stepTx tName [] stTwo0 ownScript stTwo1
    partStep2Tx = stepTx tName [] stTwo1 scanHash stTwoDone
    compCertTx = stepTx tName certRefs stChunk0 scanHash stChunkDone

    compWrongOwnTx = stepTx tName [] stTwo0 ownScript stTwoDone
    partWrongScanTx = stepTx tName [] stTwo0 scanHash stTwo1
    badFieldIdxTx = stepTx tName [] (walkStateD biTwo 1 1 1 (cursorD bTwo 6 0 (grammarDigest cpTwo0)) False False False) scanHash stTwoDone
    badPhaseTx = stepTx tName [] (walkStateD biTwo 1 1 1 (cursorD bTwo 8 1 (grammarDigest cpTwo0)) False False False) scanHash stTwoDone
    badCpFieldTx = stepTx tName [] (walkStateD biTwo 1 1 1 (cursorD bTwo 8 0 (grammarDigest cpField6)) False False False) scanHash stTwoDone
    emptyWrongCompTx = stepTx tName [] stEmpty0 scanHash (walkStateD biEmpty 0 0 0 (cursorD bEmpty 8 1 walkEmpty0) False False False)

-- P037.3: unused_redeemer/redeemer_scan.main ----------------------------------

unusedScanParams :: CurrencySymbol -> [Data]
unusedScanParams thread = [B claimStartHash, B terminalHash, B (symbolBytes thread), B fpPolicy]

unusedScanCases :: [Case]
unusedScanCases =
  [ -- Scan arm (arm 0)
    spend params "Scan: hit at index 0 stops early (reached=True, complete=False)" Accept scanHit0Tx (scanRed 0 0 op3 w3Cp0 16)
  , spend params "Scan: multi-batch budget=1 advances then reaches index 1" Accept scanStep1Tx (scanRed 0 0 op3 w3Cp0 1)
  , spend params "Scan: second batch reaches index 1 without duplicate" Accept scanStep2Tx (scanRed 0 0 op3 w3Cp1 1)
  , spend params "Scan: earlier duplicate sets repeated=True and reached=True" Accept scanDupTx (scanRed 0 0 opDup wDupCp0 16)
  , spend params "Scan: out-of-range index exhausts field (reached=False, complete=True)" Accept scanOorTx (scanRed 0 0 op3 w3Cp0 16)
  , spend params "Scan: out-of-range index with prior pointer match sets repeated=True" Accept scanOorRepTx (scanRed 0 0 op3 w3Cp0 16)
  , spend params "Scan: empty field 8 completes (reached=False, complete=True)" Accept scanEmptyTx (scanRed 0 0 opEmpty wEmptyCp0 16)
  , spend params "Scan: budget=0 is accepted no-op" Accept scanZeroBudgetTx (scanRed 0 0 op3 w3Cp0 0)
  , spend params "Scan: uint64 max pointer index & >19B item accepted" Accept scanUint64Tx (scanRed 0 0 opMax wMaxCp0 16)
  , spend params "Scan: chunked certified carriage across chunk boundary accepted" Accept scanChunkedTx (scanRed 0 0 opChunk wChunkCp0 16)
  , spend params "Scan: budget=17 (> scan_batch) refused" Reject scanHit0Tx (scanRed 0 0 op3 w3Cp0 17)
  , spend params "Scan: misdeclared pointer_tag at redeemer_index refused" Reject scanWrongTagTx (scanRed 0 0 op3 w3Cp0 16)
  , spend params "Scan: misdeclared pointer_index at redeemer_index refused" Reject scanWrongIdxTx (scanRed 0 0 op3 w3Cp0 16)
  , spend params "Scan: non-minimal CBOR pointer index (0x18 0x07) refused" Reject scanNonMinTx (scanRed 0 0 opNonMin wNonMinCp0 16)
  , spend params "Scan: wrong outer array head (0x83) refused" Reject scanBadArrTx (scanRed 0 0 opBadArr wBadArrCp0 16)
  , spend params "Scan: truncated item (0x84 0x00) refused" Reject scanTruncTx (scanRed 0 0 opTrunc wTruncCp0 16)
  , spend params "Scan: leaving ownScript refused" Reject scanLeaveOwnTx (scanRed 0 0 op3 w3Cp0 16)
  , spend params "Scan: tampered repeated=True on unique hit refused" Reject scanTamperRepTx (scanRed 0 0 op3 w3Cp0 16)
  , spend params "Scan: stale checkpoint bytes refused" Reject scanStep2Tx (scanRed 0 0 op3 w3Cp0 1)
  , spend params "Scan: cursor in Certifying phase refused" Reject scanCertPhaseTx (scanRed 0 0 op3 w3Cp0 16)
  , -- Finish arm (arm 1)
    spend params "Finish: unique Spend(0) -> claim_start (kind=0)" Accept finSpendTx (finRed 0 0)
  , spend params "Finish: unique Mint(1) -> claim_start (kind=1)" Accept finMintTx (finRed 0 0)
  , spend params "Finish: unique Reward(3) -> claim_start (kind=2)" Accept finObserveTx (finRed 0 0)
  , spend params "Finish: unique Receive(6) -> claim_start (kind=3)" Accept finReceiveTx (finRed 0 0)
  , spend params "Finish: unique invalid tag(2) -> claim_start (kind=-1)" Accept finInvalidTagTx (finRed 0 0)
  , spend params "Finish: repeated -> terminal (RedeemerRepeated)" Accept finRepeatedTx (finRed 0 0)
  , spend params "Finish: out-of-range exhausted -> terminal (RedeemerOutOfRange)" Accept finOorTx (finRed 0 0)
  , spend params "Finish: out-of-range with repeated=True still emits RedeemerOutOfRange" Accept finOorRepTx (finRed 0 0)
  , spend params "Finish: unique hit routed to terminal refused" Reject finUniqueToTermTx (finRed 0 0)
  , spend params "Finish: repeated routed to claim_start refused" Reject finRepToClaimTx (finRed 0 0)
  , spend params "Finish: out-of-range routed to claim_start refused" Reject finOorToClaimTx (finRed 0 0)
  , spend params "Finish: unwalked (!reached && !complete) refused" Reject finUnwalkedTx (finRed 0 0)
  , spend params "Finish: cursor in Certifying phase refused" Reject finCertPhaseTx (finRed 0 0)
  , spend params "invalid ActionV1 tag 2 refused" Reject finSpendTx (Constr 1 [Constr 2 [I 0, I 0]])
  , -- ShapeOnly cases
    spend params "ShapeOnly: Scan ProgressArgsV1 extra trailing field" (ShapeOnly "only input_index, output_index, opening, checkpoint_bytes and budget are read; trailing field is unread") scanHit0Tx (Constr 1 [Constr 0 [Constr 0 [I 0, I 0, op3, B w3Cp0, I 16, I 9]]])
  , spend params "ShapeOnly: Scan outer arm extra trailing field" (ShapeOnly "only field 0 (args) of Scan is read; trailing field is unread") scanHit0Tx (Constr 1 [Constr 0 [Constr 0 [I 0, I 0, op3, B w3Cp0, I 16], I 9]])
  , spend params "ShapeOnly: Finish extra trailing field" (ShapeOnly "only input_index and output_index of Finish are read; trailing field is unread") finSpendTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
  ]
    <> continueCases "Finish" params threadCs tName finSpendTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress claimStartHash) tx) in finRed i o)
    <> cancelCases unusedScanParams tName (some stFinSpend)
  where
    params = unusedScanParams threadCs
    tName = BS.pack unusedCat4 <> bytes 28 0x13
    scanRed i o op cp bgt = Constr 1 [Constr 0 [Constr 0 [I i, I o, op, B cp, I bgt]]]
    finRed i o = Constr 1 [Constr 1 [I i, I o]]
    srcIdx = sourceIndexD emptyRoot 0

    items3 = [redeemerItem 0 0, redeemerItem 1 2, redeemerItem 6 5]
    itemsDup = [redeemerItem 3 4, redeemerItem 0 0, redeemerItem 3 4]
    uint64Max = 18_446_744_073_709_551_615 :: Integer
    itemsMax = [longRedeemerItem 6 uint64Max]
    itemsChunk = [chunkedRedeemerItem 0 0, redeemerItem 6 3]
    itemsNonMin = ["\x84\x06\x18\x07\x41\x00\x82\x01\x02"]
    itemsBadArr = ["\x83\x00\x00\x41\x00"]
    itemsTrunc = ["\x84\x00"]

    tf3 = mkTxFixture baseBody {bRedeemers = items3}
    tfDup = mkTxFixture baseBody {bRedeemers = itemsDup}
    tfEmpty = mkTxFixture baseBody {bRedeemers = []}
    tfMax = mkTxFixture baseBody {bRedeemers = itemsMax}
    tfChunk = mkTxFixture baseBody {bRedeemers = itemsChunk}
    tfNonMin = mkTxFixture baseBody {bRedeemers = itemsNonMin}
    tfBadArr = mkTxFixture baseBody {bRedeemers = itemsBadArr}
    tfTrunc = mkTxFixture baseBody {bRedeemers = itemsTrunc}

    bOf tf = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False rootA
    biOf tf = boundIndexD (bOf tf) srcIdx
    opOf tf = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (inlineC (tf.tfFields !! 8))

    b3 = bOf tf3
    bi3 = biOf tf3
    op3 = opOf tf3
    opDup = opOf tfDup
    opEmpty = opOf tfEmpty
    opMax = opOf tfMax
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 8
    opChunk = witnessOpening tfChunk.tfCompactNormal tfChunk.tfWitnessSetData chunkCarriage
    opNonMin = opOf tfNonMin
    opBadArr = opOf tfBadArr
    opTrunc = opOf tfTrunc

    w3Cp0 = walkCpAt tf3.tfTxId 8 items3 0
    w3Cp1 = walkCpAt tf3.tfTxId 8 items3 1
    w3Cp2 = walkCpAt tf3.tfTxId 8 items3 2
    w3Cp3 = walkCpAt tf3.tfTxId 8 items3 3
    wDupCp0 = walkCpAt tfDup.tfTxId 8 itemsDup 0
    wDupCp3 = walkCpAt tfDup.tfTxId 8 itemsDup 3
    wEmptyCp0 = walkCpAt tfEmpty.tfTxId 8 [] 0
    wMaxCp0 = walkCpAt tfMax.tfTxId 8 itemsMax 0
    wMaxCp1 = walkCpAt tfMax.tfTxId 8 itemsMax 1
    wChunkCp0 = walkCpAt tfChunk.tfTxId 8 itemsChunk 0
    wChunkCp2 = walkCpAt tfChunk.tfTxId 8 itemsChunk 2
    wNonMinCp0 = walkCpAt tfNonMin.tfTxId 8 itemsNonMin 0
    wBadArrCp0 = walkCpAt tfBadArr.tfTxId 8 itemsBadArr 0
    wTruncCp0 = walkCpAt tfTrunc.tfTxId 8 itemsTrunc 0

    wCur b cp = cursorD b 8 1 (walkDigest cp)

    -- Scan cases
    stHit0In = walkStateD bi3 0 0 0 (wCur b3 w3Cp0) False False False
    stHit0Out = walkStateD bi3 0 0 0 (wCur b3 w3Cp1) False True False
    scanHit0Tx = stepTx tName [] stHit0In ownScript stHit0Out

    stIdx1In0 = walkStateD bi3 1 1 2 (wCur b3 w3Cp0) False False False
    stIdx1Mid = walkStateD bi3 1 1 2 (wCur b3 w3Cp1) False False False
    stIdx1Hit = walkStateD bi3 1 1 2 (wCur b3 w3Cp2) False True False
    scanStep1Tx = stepTx tName [] stIdx1In0 ownScript stIdx1Mid
    scanStep2Tx = stepTx tName [] stIdx1Mid ownScript stIdx1Hit

    stDupIn = walkStateD (biOf tfDup) 2 3 4 (wCur (bOf tfDup) wDupCp0) False False False
    stDupOut = walkStateD (biOf tfDup) 2 3 4 (wCur (bOf tfDup) wDupCp3) True True True
    scanDupTx = stepTx tName [] stDupIn ownScript stDupOut

    stOorIn = walkStateD bi3 5 0 9 (wCur b3 w3Cp0) False False False
    stOorOut = walkStateD bi3 5 0 9 (wCur b3 w3Cp3) False False True
    scanOorTx = stepTx tName [] stOorIn ownScript stOorOut

    stOorRepIn = walkStateD bi3 5 0 0 (wCur b3 w3Cp0) False False False
    stOorRepOut = walkStateD bi3 5 0 0 (wCur b3 w3Cp3) True False True
    scanOorRepTx = stepTx tName [] stOorRepIn ownScript stOorRepOut

    stEmptyIn = walkStateD (biOf tfEmpty) 0 0 0 (wCur (bOf tfEmpty) wEmptyCp0) False False False
    stEmptyOut = walkStateD (biOf tfEmpty) 0 0 0 (wCur (bOf tfEmpty) wEmptyCp0) False False True
    scanEmptyTx = stepTx tName [] stEmptyIn ownScript stEmptyOut

    scanZeroBudgetTx = stepTx tName [] stHit0In ownScript stHit0In

    stMaxIn = walkStateD (biOf tfMax) 0 6 uint64Max (wCur (bOf tfMax) wMaxCp0) False False False
    stMaxOut = walkStateD (biOf tfMax) 0 6 uint64Max (wCur (bOf tfMax) wMaxCp1) False True True
    scanUint64Tx = stepTx tName [] stMaxIn ownScript stMaxOut

    stChunkIn = walkStateD (biOf tfChunk) 1 6 3 (wCur (bOf tfChunk) wChunkCp0) False False False
    stChunkOut = walkStateD (biOf tfChunk) 1 6 3 (wCur (bOf tfChunk) wChunkCp2) False True True
    scanChunkedTx = stepTx tName chunkRefs stChunkIn ownScript stChunkOut

    scanWrongTagTx = stepTx tName [] (walkStateD bi3 0 1 0 (wCur b3 w3Cp0) False False False) ownScript (walkStateD bi3 0 1 0 (wCur b3 w3Cp1) False True False)
    scanWrongIdxTx = stepTx tName [] (walkStateD bi3 0 0 1 (wCur b3 w3Cp0) False False False) ownScript (walkStateD bi3 0 0 1 (wCur b3 w3Cp1) False True False)
    scanNonMinTx = stepTx tName [] (walkStateD (biOf tfNonMin) 0 6 7 (wCur (bOf tfNonMin) wNonMinCp0) False False False) ownScript (walkStateD (biOf tfNonMin) 0 6 7 (wCur (bOf tfNonMin) wNonMinCp0) False True True)
    scanBadArrTx = stepTx tName [] (walkStateD (biOf tfBadArr) 0 0 0 (wCur (bOf tfBadArr) wBadArrCp0) False False False) ownScript (walkStateD (biOf tfBadArr) 0 0 0 (wCur (bOf tfBadArr) wBadArrCp0) False True True)
    scanTruncTx = stepTx tName [] (walkStateD (biOf tfTrunc) 0 0 0 (wCur (bOf tfTrunc) wTruncCp0) False False False) ownScript (walkStateD (biOf tfTrunc) 0 0 0 (wCur (bOf tfTrunc) wTruncCp0) False True True)
    scanLeaveOwnTx = stepTx tName [] stHit0In claimStartHash stHit0Out
    scanTamperRepTx = stepTx tName [] stHit0In ownScript (walkStateD bi3 0 0 0 (wCur b3 w3Cp1) True True False)
    scanCertPhaseTx = stepTx tName [] (walkStateD bi3 0 0 0 (cursorD b3 8 0 (walkDigest w3Cp0)) False False False) ownScript stHit0Out

    -- Finish cases
    ctxFor rIdx kind pIdx = claimContextD bi3 none (redeemerPointerTarget rIdx (coordD kind pIdx))

    stFinSpend = walkStateD bi3 0 0 0 (wCur b3 w3Cp1) False True False
    finSpendTx = stepTx tName [] stFinSpend claimStartHash (ctxFor 0 0 0)

    stFinMint = walkStateD bi3 1 1 2 (wCur b3 w3Cp2) False True False
    finMintTx = stepTx tName [] stFinMint claimStartHash (ctxFor 1 1 2)

    stFinObs = walkStateD bi3 0 3 4 (wCur b3 w3Cp1) False True False
    finObserveTx = stepTx tName [] stFinObs claimStartHash (ctxFor 0 2 4)

    stFinRec = walkStateD bi3 2 6 5 (wCur b3 w3Cp3) False True True
    finReceiveTx = stepTx tName [] stFinRec claimStartHash (ctxFor 2 3 5)

    stFinInvalidTag = walkStateD bi3 0 2 7 (wCur b3 w3Cp1) False True False
    finInvalidTagTx = stepTx tName [] stFinInvalidTag claimStartHash (ctxFor 0 (-1) 7)

    stFinRep = walkStateD bi3 2 3 4 (wCur b3 w3Cp3) True True True
    finRepeatedTx = stepTx tName [] stFinRep terminalHash (finalStateD (ctxFor 2 2 4) redeemerRepeatedFact)

    stFinOor = walkStateD bi3 5 0 9 (wCur b3 w3Cp3) False False True
    finOorTx = stepTx tName [] stFinOor terminalHash (finalStateD (ctxFor 5 0 9) redeemerOutOfRangeFact)

    stFinOorRep = walkStateD bi3 5 0 0 (wCur b3 w3Cp3) True False True
    finOorRepTx = stepTx tName [] stFinOorRep terminalHash (finalStateD (ctxFor 5 0 0) redeemerOutOfRangeFact)

    finUniqueToTermTx = stepTx tName [] stFinSpend terminalHash (finalStateD (ctxFor 0 0 0) redeemerRepeatedFact)
    finRepToClaimTx = stepTx tName [] stFinRep claimStartHash (ctxFor 2 2 4)
    finOorToClaimTx = stepTx tName [] stFinOor claimStartHash (ctxFor 5 0 0)
    finUnwalkedTx = stepTx tName [] stIdx1Mid terminalHash (finalStateD (ctxFor 1 1 2) redeemerOutOfRangeFact)
    finCertPhaseTx = stepTx tName [] (walkStateD bi3 0 0 0 (cursorD b3 8 0 (walkDigest w3Cp1)) False True False) claimStartHash (ctxFor 0 0 0)

-- =============================================================================
-- P038: missing_redeemer
-- =============================================================================

missingRedeemerTests :: Ledger -> TestTree
missingRedeemerTests ledger =
  testGroup
    "missing_redeemer (P038)"
    [ diffScript
        ledger
        "fraud_proofs/missing_redeemer/family_entry.main"
        missingEntryCases
        (purposeCases (missingEntryParams threadCs))
    , diffScript
        ledger
        "fraud_proofs/missing_redeemer/step_02.main"
        missingStep02Cases
        (purposeCases (missingStep02Params threadCs))
    , diffScript
        ledger
        "fraud_proofs/missing_redeemer/step_03.main"
        missingStep03Cases
        (purposeCases (missingStep03Params threadCs))
    , diffScript
        ledger
        "fraud_proofs/missing_redeemer/step_04.main"
        missingStep04Cases
        (purposeCases (missingStep04Params threadCs))
    ]

-- P038.1: missing_redeemer/family_entry.main ----------------------------------

missingEntryParams :: CurrencySymbol -> [Data]
missingEntryParams thread = [B purposeSelectHash, B claimStartHash, B (symbolBytes thread)]

missingEntryCases :: [Case]
missingEntryCases =
  [ spend params "Observe: accepted subject -> purpose_select unchanged" Accept obsAccTx (obsRed 0 0)
  , spend params "Observe: forced rejected subject -> purpose_select unchanged" Accept obsRejTx (obsRed 0 0)
  , spend params "Observe: tampered output binding refused" Reject obsTamperTx (obsRed 0 0)
  , spend params "Observe: routed to claim_start_hash refused" Reject obsWrongHashTx (obsRed 0 0)
  , spend params "Claim: RedeemerMissing (tag 32) -> claim_start (observed=None)" Accept claimValidTx (claimRed 0 0)
  , spend params "Claim: accepted leaf (None reason) refused" Reject claimAcceptedTx (claimRed 0 0)
  , spend params "Claim: ScriptSourceMissing (tag 31) refused" Reject claimTag31Tx (claimRed 0 0)
  , spend params "Claim: UnusedRedeemer (tag 34) refused" Reject claimTag34Tx (claimRed 0 0)
  , spend params "Claim: invented Some observation refused" Reject claimInventedObsTx (claimRed 0 0)
  , spend params "Claim: routed to purpose_select_hash refused" Reject claimWrongHashTx (claimRed 0 0)
  , spend params "invalid ActionV1 tag 2 refused" Reject obsAccTx (Constr 1 [Constr 2 [I 0, I 0]])
  , spend params "thread with None state refused" Reject (obsAccTx {inputs = [threadIn tName (stepDatum none)]}) (obsRed 0 0)
  , spend params "ShapeOnly: Observe extra trailing field" (ShapeOnly "only input_index and output_index of Observe are read; trailing field is unread") obsAccTx (Constr 1 [Constr 0 [I 0, I 0, I 9]])
  , spend params "ShapeOnly: Claim extra trailing field" (ShapeOnly "only input_index and output_index of Claim are read; trailing field is unread") claimValidTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
  ]
    <> continueCases "Observe" params threadCs tName obsAccTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress purposeSelectHash) tx) in obsRed i o)
    <> cancelCases missingEntryParams tName (some biAcc)
  where
    params = missingEntryParams threadCs
    tName = BS.pack missingCat4 <> bytes 28 0x21
    obsRed i o = Constr 1 [Constr 0 [I i, I o]]
    claimRed i o = Constr 1 [Constr 1 [I i, I o]]
    srcIdx = sourceIndexD emptyRoot 0

    biFor subj = boundIndexD (boundV1D subj "" False rootA) srcIdx
    biAcc = biFor (acceptedSubject rootA)
    biRej32 = biFor (forcedSubject rootA "\x00" (Just (rRedeemerMissing 0 0)))
    biRej31 = biFor (forcedSubject rootA "\x00" (Just (rScriptSourceMissing 0 0)))
    biRej34 = biFor (forcedSubject rootA "\x00" (Just (rUnusedRedeemer 0)))

    claimCtx bi = claimContextD bi none leafPurposeTarget

    obsAccTx = stepTx tName [] biAcc purposeSelectHash biAcc
    obsRejTx = stepTx tName [] biRej32 purposeSelectHash biRej32
    obsTamperTx = stepTx tName [] biAcc purposeSelectHash biRej32
    obsWrongHashTx = stepTx tName [] biAcc claimStartHash biAcc

    claimValidTx = stepTx tName [] biRej32 claimStartHash (claimCtx biRej32)
    claimAcceptedTx = stepTx tName [] biAcc claimStartHash (claimCtx biAcc)
    claimTag31Tx = stepTx tName [] biRej31 claimStartHash (claimCtx biRej31)
    claimTag34Tx = stepTx tName [] biRej34 claimStartHash (claimCtx biRej34)
    claimInventedObsTx = stepTx tName [] biRej32 claimStartHash (claimContextD biRej32 (some (I 0)) leafPurposeTarget)
    claimWrongHashTx = stepTx tName [] biRej32 purposeSelectHash (claimCtx biRej32)

-- P038.2: missing_redeemer/step_02.main ---------------------------------------

missingStep02Params :: CurrencySymbol -> [Data]
missingStep02Params thread = [B nextHash, B (symbolBytes thread), B fpPolicy]

missingStep02Cases :: [Case]
missingStep02Cases =
  [ spend params "valid open: PlutusV3 (tag 3, normal) -> next_step_hash" Accept v3NormalTx (s2Red 0 0 opNormal)
  , spend params "valid open: MidgardV1 (tag 128, forced, empty field 8) -> next_step_hash" Accept midgardForcedTx (s2Red 0 0 opForced)
  , spend params "valid open: PlutusV3 with chunked certified carriage -> next_step_hash" Accept v3CertTx (s2Red 0 0 opChunkCert)
  , spend params "native script source (tag 0) refused" Reject nativeRefusedTx (s2Red 0 0 opNormal)
  , spend params "PlutusV2 script source (tag 2) refused" Reject v2RefusedTx (s2Red 0 0 opNormal)
  , spend params "absent purpose (None) refused" Reject noPurposeTx (s2Red 0 0 opNormal)
  , spend params "absent source (None) refused" Reject noSourceTx (s2Red 0 0 opNormal)
  , spend params "actual.coordinate /= selection.coordinate refused" Reject coordMismatchTx (s2Red 0 0 opNormal)
  , spend params "source.script_hash /= actual.script_hash refused" Reject hashMismatchTx (s2Red 0 0 opNormal)
  , spend params "wrong next_step_hash refused" Reject wrongNextTx (s2Red 0 0 opNormal)
  , spend params "tampered output found=True refused" Reject badFoundTx (s2Red 0 0 opNormal)
  , spend params "tampered output complete=True refused" Reject badCompTx (s2Red 0 0 opNormal)
  , spend params "body opening (tag 0) under witness anchor refused" Reject v3NormalTx (s2Red 0 0 (bodyOpening tfNorm.tfCompactNormal (inlineC (tfNorm.tfFields !! 8))))
  , spend params "wrong witness_set_hash in opening refused" Reject v3NormalTx (s2Red 0 0 opForced)
  , spend params "ShapeOnly: Args extra trailing field" (ShapeOnly "only input_index, output_index and opening are read; trailing field is unread") v3NormalTx (Constr 1 [Constr 0 [I 0, I 0, opNormal, I 9]])
  , spend params "ShapeOnly: Args wrong constructor tag" (ShapeOnly "one-constructor Args record has no arm to select; all three fields are checked as before") v3NormalTx (Constr 1 [Constr 1 [I 0, I 0, opNormal]])
  ]
    <> continueCases "step_02" params threadCs tName v3NormalTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in s2Red i o opNormal)
    <> cancelCases missingStep02Params tName (some authV3)
  where
    params = missingStep02Params threadCs
    tName = BS.pack missingCat4 <> bytes 28 0x22
    s2Red i o op = Constr 1 [Constr 0 [I i, I o, op]]
    srcIdx = sourceIndexD emptyRoot 0
    c00 = coordD 0 0
    c01 = coordD 0 1

    itemsNorm = [redeemerItem 0 0]
    itemsChunk = [chunkedRedeemerItem 0 0]
    tfNorm = mkTxFixture baseBody {bRedeemers = itemsNorm}
    tfEmpty = mkTxFixture baseBody {bRedeemers = []}
    tfChunk = mkTxFixture baseBody {bRedeemers = itemsChunk}

    bNorm = boundV1D (acceptedSubject tfNorm.tfTxId) tfNorm.tfCompactNormal False rootA
    bForced = boundV1D (forcedSubject tfEmpty.tfTxId "\x00" Nothing) tfEmpty.tfCompactForced False rootA
    bChunk = boundV1D (acceptedSubject tfChunk.tfTxId) tfChunk.tfCompactNormal False rootA

    opNormal = witnessOpening tfNorm.tfCompactNormal tfNorm.tfWitnessSetData (inlineC (tfNorm.tfFields !! 8))
    opForced = witnessOpening tfEmpty.tfCompactForced tfEmpty.tfWitnessSetData (inlineC (tfEmpty.tfFields !! 8))
    (certRefs, certCarriage) = fixtureChunkedRefs tfChunk 8
    opChunkCert = witnessOpening tfChunk.tfCompactNormal tfChunk.tfWitnessSetData certCarriage

    curNorm = cursorD bNorm 8 0 (grammarDigest (grammarCpAt tfNorm.tfTxId 8 itemsNorm 0))
    curForced = cursorD bForced 8 0 (grammarDigest (grammarCpAt tfEmpty.tfTxId 8 [] 0))
    curChunk = cursorD bChunk 8 0 (grammarDigest (grammarCpAt tfChunk.tfTxId 8 itemsChunk 0))

    mkAuth b coord pOpt sOpt = sourceSelectionV1D (selectionV1D b srcIdx coord pOpt) sOpt
    mkOut auth cur fnd comp = scanStateD auth (pointerStateD cur c00 fnd comp)

    authV3 = mkAuth bNorm c00 (some (purposeV1D c00 scriptHashA)) (some (sourceV1D 3 scriptHashA))
    authV3Chunk = mkAuth bChunk c00 (some (purposeV1D c00 scriptHashA)) (some (sourceV1D 3 scriptHashA))
    authMidgard = mkAuth bForced c00 (some (purposeV1D c00 scriptHashA)) (some (sourceV1D 128 scriptHashA))
    authNative = mkAuth bNorm c00 (some (purposeV1D c00 scriptHashA)) (some (sourceV1D 0 scriptHashA))
    authV2 = mkAuth bNorm c00 (some (purposeV1D c00 scriptHashA)) (some (sourceV1D 2 scriptHashA))
    authNoPurpose = mkAuth bNorm c00 none (some (sourceV1D 3 scriptHashA))
    authNoSource = mkAuth bNorm c00 (some (purposeV1D c00 scriptHashA)) none
    authCoordMis = mkAuth bNorm c00 (some (purposeV1D c01 scriptHashA)) (some (sourceV1D 3 scriptHashA))
    authHashMis = mkAuth bNorm c00 (some (purposeV1D c00 scriptHashA)) (some (sourceV1D 3 scriptHashB))

    v3NormalTx = stepTx tName [] authV3 nextHash (mkOut authV3 curNorm False False)
    midgardForcedTx = stepTx tName [] authMidgard nextHash (mkOut authMidgard curForced False False)
    v3CertTx = stepTx tName certRefs authV3Chunk nextHash (mkOut authV3Chunk curChunk False False)
    nativeRefusedTx = stepTx tName [] authNative nextHash (mkOut authNative curNorm False False)
    v2RefusedTx = stepTx tName [] authV2 nextHash (mkOut authV2 curNorm False False)
    noPurposeTx = stepTx tName [] authNoPurpose nextHash (mkOut authNoPurpose curNorm False False)
    noSourceTx = stepTx tName [] authNoSource nextHash (mkOut authNoSource curNorm False False)
    coordMismatchTx = stepTx tName [] authCoordMis nextHash (mkOut authCoordMis curNorm False False)
    hashMismatchTx = stepTx tName [] authHashMis nextHash (mkOut authHashMis curNorm False False)
    wrongNextTx = stepTx tName [] authV3 otherHash (mkOut authV3 curNorm False False)
    badFoundTx = stepTx tName [] authV3 nextHash (mkOut authV3 curNorm True False)
    badCompTx = stepTx tName [] authV3 nextHash (mkOut authV3 curNorm False True)

-- P038.3: missing_redeemer/step_03.main ---------------------------------------

missingStep03Params :: CurrencySymbol -> [Data]
missingStep03Params thread = [B nextHash, B (symbolBytes thread), B fpPolicy]

missingStep03Cases :: [Case]
missingStep03Cases =
  [ spend params "complete single-batch (non-empty) -> next_step_hash (complete=False)" Accept compTwoTx (progRed 0 0 opTwo cpTwo0 16)
  , spend params "complete single-batch (empty field 8) -> next_step_hash (complete=True)" Accept compEmptyTx (progRed 0 0 opEmpty cpEmpty0 1)
  , spend params "partial batch (budget=1 on 2 items) -> loops to ownScript (Certifying)" Accept part1Tx (progRed 0 0 opTwo cpTwo0 1)
  , spend params "second batch (budget=1 on last item) -> next_step_hash (Walking)" Accept part2Tx (progRed 0 0 opTwo cpTwo1 1)
  , spend params "complete batch routed to ownScript refused" Reject compWrongOwnTx (progRed 0 0 opTwo cpTwo0 16)
  , spend params "partial batch routed to next_step_hash refused" Reject partWrongNextTx (progRed 0 0 opTwo cpTwo0 1)
  , spend params "input with complete=True refused" Reject alreadyCompTx (progRed 0 0 opTwo cpTwo0 16)
  , spend params "input with found=True refused" Reject alreadyFoundTx (progRed 0 0 opTwo cpTwo0 16)
  , spend params "budget = 0 refused" Reject part1Tx (progRed 0 0 opTwo cpTwo0 0)
  , spend params "budget = 17 (> scan_batch) refused" Reject compTwoTx (progRed 0 0 opTwo cpTwo0 17)
  , spend params "cursor in Walking phase refused" Reject walkingPhaseTx (progRed 0 0 opTwo cpTwo0 16)
  , spend params "ShapeOnly: ProgressArgsV1 extra trailing field" (ShapeOnly "only input_index, output_index, opening, checkpoint_bytes and budget are read; trailing field is unread") compTwoTx (Constr 1 [Constr 0 [I 0, I 0, opTwo, B cpTwo0, I 16, I 9]])
  , spend params "ShapeOnly: ProgressArgsV1 wrong constructor tag" (ShapeOnly "one-constructor ProgressArgsV1 record has no arm to select; all five fields are checked as before") compTwoTx (Constr 1 [Constr 1 [I 0, I 0, opTwo, B cpTwo0, I 16]])
  ]
    <> continueCases "step_03" params threadCs tName compTwoTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in progRed i o opTwo cpTwo0 16)
    <> cancelCases missingStep03Params tName (some stTwo0)
  where
    params = missingStep03Params threadCs
    tName = BS.pack missingCat4 <> bytes 28 0x23
    progRed i o op cp bgt = Constr 1 [Constr 0 [I i, I o, op, B cp, I bgt]]
    srcIdx = sourceIndexD emptyRoot 0
    c00 = coordD 0 0

    itemsTwo = [redeemerItem 0 0, redeemerItem 3 1]
    tfTwo = mkTxFixture baseBody {bRedeemers = itemsTwo}
    tfEmpty = mkTxFixture baseBody {bRedeemers = []}

    bTwo = boundV1D (acceptedSubject tfTwo.tfTxId) tfTwo.tfCompactNormal False rootA
    bEmpty = boundV1D (acceptedSubject tfEmpty.tfTxId) tfEmpty.tfCompactNormal False rootA
    authTwo = sourceSelectionV1D (selectionV1D bTwo srcIdx c00 (some (purposeV1D c00 scriptHashA))) (some (sourceV1D 3 scriptHashA))
    authEmpty = sourceSelectionV1D (selectionV1D bEmpty srcIdx c00 (some (purposeV1D c00 scriptHashA))) (some (sourceV1D 3 scriptHashA))

    opTwo = witnessOpening tfTwo.tfCompactNormal tfTwo.tfWitnessSetData (inlineC (tfTwo.tfFields !! 8))
    opEmpty = witnessOpening tfEmpty.tfCompactNormal tfEmpty.tfWitnessSetData (inlineC (tfEmpty.tfFields !! 8))

    cpTwo0 = grammarCpAt tfTwo.tfTxId 8 itemsTwo 0
    cpTwo1 = grammarCpAt tfTwo.tfTxId 8 itemsTwo 1
    cpEmpty0 = grammarCpAt tfEmpty.tfTxId 8 [] 0

    wTwo0 = walkDigest (walkCpAt tfTwo.tfTxId 8 itemsTwo 0)
    wEmpty0 = walkDigest (walkCpAt tfEmpty.tfTxId 8 [] 0)

    stTwo0 = scanStateD authTwo (pointerStateD (cursorD bTwo 8 0 (grammarDigest cpTwo0)) c00 False False)
    stTwo1 = scanStateD authTwo (pointerStateD (cursorD bTwo 8 0 (grammarDigest cpTwo1)) c00 False False)
    stTwoDone = scanStateD authTwo (pointerStateD (cursorD bTwo 8 1 wTwo0) c00 False False)
    stEmpty0 = scanStateD authEmpty (pointerStateD (cursorD bEmpty 8 0 (grammarDigest cpEmpty0)) c00 False False)
    stEmptyDone = scanStateD authEmpty (pointerStateD (cursorD bEmpty 8 1 wEmpty0) c00 False True)

    compTwoTx = stepTx tName [] stTwo0 nextHash stTwoDone
    compEmptyTx = stepTx tName [] stEmpty0 nextHash stEmptyDone
    part1Tx = stepTx tName [] stTwo0 ownScript stTwo1
    part2Tx = stepTx tName [] stTwo1 nextHash stTwoDone
    compWrongOwnTx = stepTx tName [] stTwo0 ownScript stTwoDone
    partWrongNextTx = stepTx tName [] stTwo0 nextHash stTwo1
    alreadyCompTx = stepTx tName [] (scanStateD authTwo (pointerStateD (cursorD bTwo 8 0 (grammarDigest cpTwo0)) c00 False True)) nextHash stTwoDone
    alreadyFoundTx = stepTx tName [] (scanStateD authTwo (pointerStateD (cursorD bTwo 8 0 (grammarDigest cpTwo0)) c00 True False)) nextHash stTwoDone
    walkingPhaseTx = stepTx tName [] (scanStateD authTwo (pointerStateD (cursorD bTwo 8 1 (grammarDigest cpTwo0)) c00 False False)) nextHash stTwoDone

-- P038.4: missing_redeemer/step_04.main ---------------------------------------

missingStep04Params :: CurrencySymbol -> [Data]
missingStep04Params thread = [B claimStartHash, B (symbolBytes thread), B fpPolicy]

missingStep04Cases :: [Case]
missingStep04Cases =
  [ -- Scan arm (arm 0)
    spend params "Scan: Spend(0,0) found in single batch" Accept scanSpendFoundTx (scanRed 0 0 op4 w4Cp0 16)
  , spend params "Scan: Mint(1,2) found across multi-batch (batch 1 miss)" Accept scanMintStep1Tx (scanRed 0 0 op4 w4Cp0 1)
  , spend params "Scan: Mint(1,2) found across multi-batch (batch 2 hit)" Accept scanMintStep2Tx (scanRed 0 0 op4 w4Cp1 1)
  , spend params "Scan: Observe(2,3 -> tag 3) found" Accept scanObsFoundTx (scanRed 0 0 op4 w4Cp0 16)
  , spend params "Scan: Receive(3,5 -> tag 6) found" Accept scanRecFoundTx (scanRed 0 0 op4 w4Cp0 16)
  , spend params "Scan: no matching pointer -> found=False, complete=True" Accept scanMissTx (scanRed 0 0 op4 w4Cp0 16)
  , spend params "Scan: non-matching tag 2 ignored -> found=False, complete=True" Accept scanIgnoreTag2Tx (scanRed 0 0 opTag2 wTag2Cp0 16)
  , spend params "Scan: input complete=True refused" Reject scanAlreadyCompTx (scanRed 0 0 op4 w4Cp4 16)
  , spend params "Scan: budget=0 refused" Reject scanSpendFoundTx (scanRed 0 0 op4 w4Cp0 0)
  , spend params "Scan: budget=17 (> scan_batch) refused" Reject scanSpendFoundTx (scanRed 0 0 op4 w4Cp0 17)
  , spend params "Scan: non-minimal CBOR pointer refused" Reject scanNonMinTx (scanRed 0 0 opNonMin wNonMinCp0 16)
  , spend params "Scan: leaving ownScript refused" Reject scanLeaveOwnTx (scanRed 0 0 op4 w4Cp0 16)
  , spend params "Scan: tampered found=False when pointer matched refused" Reject scanTamperFoundTx (scanRed 0 0 op4 w4Cp0 16)
  , -- Finish arm (arm 1)
    spend params "Finish: complete & found=False -> observed(redeemer_missing=True)" Accept finMissingTx (finRed 0 0)
  , spend params "Finish: complete & found=True -> observed(redeemer_missing=False)" Accept finPresentTx (finRed 0 0)
  , spend params "Finish: incomplete (complete=False) refused" Reject finIncompleteTx (finRed 0 0)
  , spend params "Finish: Certifying phase refused" Reject finCertPhaseTx (finRed 0 0)
  , spend params "Finish: cursor field_index /= 8 refused" Reject finBadFieldIdxTx (finRed 0 0)
  , spend params "Finish: cursor.bound /= selection.bound refused" Reject finBoundMismatchTx (finRed 0 0)
  , spend params "Finish: scan.coordinate /= selection.coordinate refused" Reject finCoordMismatchTx (finRed 0 0)
  , spend params "Finish: wrong next_step_hash refused" Reject finWrongNextTx (finRed 0 0)
  , spend params "Finish: inverted redeemer_missing flag refused" Reject finInvertedFlagTx (finRed 0 0)
  , spend params "invalid ActionV1 tag 2 refused" Reject finMissingTx (Constr 1 [Constr 2 [I 0, I 0]])
  , -- ShapeOnly cases
    spend params "ShapeOnly: Scan ProgressArgsV1 extra trailing field" (ShapeOnly "only input_index, output_index, opening, checkpoint_bytes and budget are read; trailing field is unread") scanSpendFoundTx (Constr 1 [Constr 0 [Constr 0 [I 0, I 0, op4, B w4Cp0, I 16, I 9]]])
  , spend params "ShapeOnly: Finish extra trailing field" (ShapeOnly "only input_index and output_index of Finish are read; trailing field is unread") finMissingTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
  ]
    <> continueCases "Finish" params threadCs tName finMissingTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress claimStartHash) tx) in finRed i o)
    <> cancelCases missingStep04Params tName (some stFinMissing)
  where
    params = missingStep04Params threadCs
    tName = BS.pack missingCat4 <> bytes 28 0x24
    scanRed i o op cp bgt = Constr 1 [Constr 0 [Constr 0 [I i, I o, op, B cp, I bgt]]]
    finRed i o = Constr 1 [Constr 1 [I i, I o]]
    srcIdx = sourceIndexD emptyRoot 0

    items4 = [redeemerItem 0 0, redeemerItem 1 2, redeemerItem 3 3, redeemerItem 6 5]
    itemsTag2 = [redeemerItem 2 0]
    itemsNonMin = ["\x84\x00\x18\x07\x41\x00\x82\x01\x02"]

    tf4 = mkTxFixture baseBody {bRedeemers = items4}
    tfTag2 = mkTxFixture baseBody {bRedeemers = itemsTag2}
    tfNonMin = mkTxFixture baseBody {bRedeemers = itemsNonMin}

    b4 = boundV1D (acceptedSubject tf4.tfTxId) tf4.tfCompactNormal False rootA
    bTag2 = boundV1D (acceptedSubject tfTag2.tfTxId) tfTag2.tfCompactNormal False rootA
    bNonMin = boundV1D (acceptedSubject tfNonMin.tfTxId) tfNonMin.tfCompactNormal False rootA

    op4 = witnessOpening tf4.tfCompactNormal tf4.tfWitnessSetData (inlineC (tf4.tfFields !! 8))
    opTag2 = witnessOpening tfTag2.tfCompactNormal tfTag2.tfWitnessSetData (inlineC (tfTag2.tfFields !! 8))
    opNonMin = witnessOpening tfNonMin.tfCompactNormal tfNonMin.tfWitnessSetData (inlineC (tfNonMin.tfFields !! 8))

    w4Cp0 = walkCpAt tf4.tfTxId 8 items4 0
    w4Cp1 = walkCpAt tf4.tfTxId 8 items4 1
    w4Cp2 = walkCpAt tf4.tfTxId 8 items4 2
    w4Cp4 = walkCpAt tf4.tfTxId 8 items4 4
    wTag2Cp0 = walkCpAt tfTag2.tfTxId 8 itemsTag2 0
    wTag2Cp1 = walkCpAt tfTag2.tfTxId 8 itemsTag2 1
    wNonMinCp0 = walkCpAt tfNonMin.tfTxId 8 itemsNonMin 0

    wCur b cp = cursorD b 8 1 (walkDigest cp)
    mkAuth b coord = sourceSelectionV1D (selectionV1D b srcIdx coord (some (purposeV1D coord scriptHashA))) (some (sourceV1D 3 scriptHashA))

    cSpend = coordD 0 0
    cMint = coordD 1 2
    cObs = coordD 2 3
    cRec = coordD 3 5
    cMiss = coordD 0 9

    authSpend = mkAuth b4 cSpend
    authMint = mkAuth b4 cMint
    authObs = mkAuth b4 cObs
    authRec = mkAuth b4 cRec
    authMiss = mkAuth b4 cMiss
    authTag2 = mkAuth bTag2 cSpend
    authNonMin = mkAuth bNonMin cSpend

    stSpend0 = scanStateD authSpend (pointerStateD (wCur b4 w4Cp0) cSpend False False)
    stSpendDone = scanStateD authSpend (pointerStateD (wCur b4 w4Cp4) cSpend True True)
    scanSpendFoundTx = stepTx tName [] stSpend0 ownScript stSpendDone

    stMint0 = scanStateD authMint (pointerStateD (wCur b4 w4Cp0) cMint False False)
    stMint1 = scanStateD authMint (pointerStateD (wCur b4 w4Cp1) cMint False False)
    stMint2 = scanStateD authMint (pointerStateD (wCur b4 w4Cp2) cMint True False)
    scanMintStep1Tx = stepTx tName [] stMint0 ownScript stMint1
    scanMintStep2Tx = stepTx tName [] stMint1 ownScript stMint2

    scanObsFoundTx = stepTx tName [] (scanStateD authObs (pointerStateD (wCur b4 w4Cp0) cObs False False)) ownScript (scanStateD authObs (pointerStateD (wCur b4 w4Cp4) cObs True True))
    scanRecFoundTx = stepTx tName [] (scanStateD authRec (pointerStateD (wCur b4 w4Cp0) cRec False False)) ownScript (scanStateD authRec (pointerStateD (wCur b4 w4Cp4) cRec True True))
    scanMissTx = stepTx tName [] (scanStateD authMiss (pointerStateD (wCur b4 w4Cp0) cMiss False False)) ownScript (scanStateD authMiss (pointerStateD (wCur b4 w4Cp4) cMiss False True))
    scanIgnoreTag2Tx = stepTx tName [] (scanStateD authTag2 (pointerStateD (wCur bTag2 wTag2Cp0) cSpend False False)) ownScript (scanStateD authTag2 (pointerStateD (wCur bTag2 wTag2Cp1) cSpend False True))

    scanAlreadyCompTx = stepTx tName [] stSpendDone ownScript stSpendDone
    scanNonMinTx = stepTx tName [] (scanStateD authNonMin (pointerStateD (wCur bNonMin wNonMinCp0) cSpend False False)) ownScript (scanStateD authNonMin (pointerStateD (wCur bNonMin wNonMinCp0) cSpend False True))
    scanLeaveOwnTx = stepTx tName [] stSpend0 claimStartHash stSpendDone
    scanTamperFoundTx = stepTx tName [] stSpend0 ownScript (scanStateD authSpend (pointerStateD (wCur b4 w4Cp4) cSpend False True))

    -- Finish cases
    obsCtx b auth missing = claimContextD (boundIndexD b srcIdx) (some (decisionV1D auth missing)) leafPurposeTarget

    stFinMissing = scanStateD authMiss (pointerStateD (wCur b4 w4Cp4) cMiss False True)
    stFinPresent = scanStateD authSpend (pointerStateD (wCur b4 w4Cp4) cSpend True True)

    finMissingTx = stepTx tName [] stFinMissing claimStartHash (obsCtx b4 authMiss True)
    finPresentTx = stepTx tName [] stFinPresent claimStartHash (obsCtx b4 authSpend False)
    finIncompleteTx = stepTx tName [] stMint2 claimStartHash (obsCtx b4 authMint False)
    finCertPhaseTx = stepTx tName [] (scanStateD authMiss (pointerStateD (cursorD b4 8 0 (walkDigest w4Cp4)) cMiss False True)) claimStartHash (obsCtx b4 authMiss True)
    finBadFieldIdxTx = stepTx tName [] (scanStateD authMiss (pointerStateD (cursorD b4 6 1 (walkDigest w4Cp4)) cMiss False True)) claimStartHash (obsCtx b4 authMiss True)
    finBoundMismatchTx = stepTx tName [] (scanStateD authMiss (pointerStateD (wCur bTag2 w4Cp4) cMiss False True)) claimStartHash (obsCtx b4 authMiss True)
    finCoordMismatchTx = stepTx tName [] (scanStateD authMiss (pointerStateD (wCur b4 w4Cp4) cSpend False True)) claimStartHash (obsCtx b4 authMiss True)
    finWrongNextTx = stepTx tName [] stFinMissing otherHash (obsCtx b4 authMiss True)
    finInvertedFlagTx = stepTx tName [] stFinMissing claimStartHash (obsCtx b4 authMiss False)
