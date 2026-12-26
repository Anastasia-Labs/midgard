{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for @unused_script_witness@ (P039: @family_entry@,
@witness_entry@, @witness_grammar@, @witness_scan@, @terminal@) against the
Aiken build.
-}
module Validators.FaultProofs.UnusedScriptWitness (tests) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  arrayHeader,
  blake,
  bs,
  certIn,
  certifiedC,
  encItem,
  fieldOf,
  fpH,
  grammarCheckpoint,
  grammarDigest,
  inlineC,
  rawC,
  rawIn,
  split,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.FaultProof.UnusedScriptWitness (unusedScriptWitnessReasonTag)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  cancelCases,
  continueCases,
  inline,
  none,
  purposeCases,
  refAt,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture

-- Protocol identity & script hashes -------------------------------------------

-- | Protocol category id for @unusedScriptWitness@ (@0000003a@).
cat4 :: [Word8]
cat4 = [0, 0, 0, 0x3a]

spendScanHash, mintGrammarHash, witnessGrammarHash, witnessScanHash, termHash :: ByteString
spendScanHash = hash28 0x61
mintGrammarHash = hash28 0x62
witnessGrammarHash = hash28 0x63
witnessScanHash = hash28 0x64
termHash = terminalHash

preRootA :: ByteString
preRootA = bytes 32 0x44

forcedKeyBytes :: ByteString
forcedKeyBytes = serialise (Constr 0 [I 1, I 0])

-- Versioned script encoding & hashing -----------------------------------------

-- | Canonical @MidgardVersionedScript@ CBOR item: @[tag, bytes(body)]@.
versionedScriptItem :: Integer -> ByteString -> ByteString
versionedScriptItem tag body =
  let tagCbor
        | tag < 24 = BS.singleton (fromInteger tag)
        | otherwise = BS.pack [0x18, fromInteger tag]
   in "\x82" <> tagCbor <> encItem body

versionedScriptHash :: Integer -> ByteString -> ByteString
versionedScriptHash tag body = blake224 (BS.cons (fromInteger tag) body)

nativeBody, v3Body, midgardBody :: ByteString
nativeBody = hex "8200581c11111111111111111111111111111111111111111111111111111111"
v3Body = hex "4d01000033222220051200120011"
midgardBody = hex "4d01000033222220051200120022"

witNative, witV3, witMidgard, witMalformed :: ByteString
witNative = versionedScriptItem 0 nativeBody
witV3 = versionedScriptItem 3 v3Body
witMidgard = versionedScriptItem 128 midgardBody
witMalformed = hex "82024100" -- invalid language tag 2

hashNative, hashV3, hashMidgard :: ByteString
hashNative = versionedScriptHash 0 nativeBody
hashV3 = versionedScriptHash 3 v3Body
hashMidgard = versionedScriptHash 128 midgardBody

-- | Oversized field-6 script witness (> 15,148 bytes) for tier-3 certified chunked carriage.
chunkedWitBody :: ByteString
chunkedWitBody = bs 15_500 0x55

witChunked :: ByteString
witChunked = versionedScriptItem 3 chunkedWitBody

hashChunked :: ByteString
hashChunked = versionedScriptHash 3 chunkedWitBody

-- Independent MPF helpers (raw ByteArray keys, matching source_index/terminal) -

nullH :: ByteString
nullH = BS.replicate 32 0

comb :: ByteString -> ByteString -> ByteString
comb a b = blake (a <> b)

nib :: ByteString -> Int -> Int
nib s i =
  let b = BS.index s (i `div` 2)
   in fromIntegral (if even i then shiftR b 4 else b .&. 0x0f)

nibs :: ByteString -> Int -> Int -> ByteString
nibs s a b = BS.pack [fromIntegral (nib s i) | i <- [a .. b - 1]]

suf :: ByteString -> Int -> ByteString
suf s c
  | even c = BS.cons 0xff (BS.drop (c `div` 2) s)
  | otherwise = BS.cons 0x10 (BS.cons (fromIntegral (nib s c)) (BS.drop ((c + 1) `div` 2) s))

merkle16 :: [ByteString] -> ByteString
merkle16 [r] = r
merkle16 xs = merkle16 (pairs xs)
  where
    pairs (a : b : rest) = comb a b : pairs rest
    pairs _ = []

sparse16 :: Int -> ByteString -> Int -> ByteString -> ByteString
sparse16 a ah b bh = merkle16 [if i == a then ah else if i == b then bh else nullH | i <- [0 .. 15]]

commonPrefix :: ByteString -> ByteString -> Int
commonPrefix a b = go 0
  where
    go i | nib a i == nib b i = go (i + 1) | otherwise = i

-- | Single-leaf MPF for raw ByteArray key and Data value (serialised via @cbor.serialise@).
oneLeafMpfRaw :: ByteString -> Data -> (ByteString, Data)
oneLeafMpfRaw k v = (comb (suf (blake k) 0) (blake (serialise v)), List [])

-- | Two-leaf MPF for raw ByteArray keys and Data values.
twoLeafMpfRaw :: (ByteString, Data) -> (ByteString, Data) -> (ByteString, Data, Data)
twoLeafMpfRaw (k1, v1) (k2, v2) = (root, proof1, proof2)
  where
    p1 = blake k1
    p2 = blake k2
    vh1 = blake (serialise v1)
    vh2 = blake (serialise v2)
    sk = commonPrefix p1 p2
    pref = nibs p1 0 sk
    root = comb pref (sparse16 (nib p1 sk) (comb (suf p1 (sk + 1)) vh1) (nib p2 sk) (comb (suf p2 (sk + 1)) vh2))
    proof1 = List [Constr 2 [I (toInteger sk), B p2, B vh2]]
    proof2 = List [Constr 2 [I (toInteger sk), B p1, B vh1]]

-- Checkpoints & chunked refs --------------------------------------------------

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

-- Wire constructors -----------------------------------------------------------

boundV1D :: Data -> ByteString -> Bool -> ByteString -> Data
boundV1D subj compact netMismatch preRoot =
  Constr 0 [subj, B compact, Constr 0 [boolD netMismatch], B preRoot]

sourceIndexD :: ByteString -> Integer -> Data
sourceIndexD r n = Constr 0 [B r, I n]

boundIndexD :: Data -> Data -> Data
boundIndexD b idx = Constr 0 [b, idx]

cursorD :: Data -> Integer -> Integer -> ByteString -> Data
cursorD b fieldIdx phaseTag cpHash = Constr 0 [b, I fieldIdx, Constr phaseTag [], B cpHash]

factsD :: Integer -> Data -> Bool -> Data
factsD bitmap probeOpt reached = Constr 0 [I bitmap, probeOpt, boolD reached]

allPurposesStateD :: Data -> Data -> Data -> Bool -> Data
allPurposesStateD cur srcIdx facts comp = Constr 0 [cur, srcIdx, facts, boolD comp]

resultV1D :: Data -> Data -> Data -> Data
resultV1D b srcIdx facts = Constr 0 [b, srcIdx, facts]

walkStateD :: Data -> Integer -> Data -> Data -> Bool -> Data
walkStateD res sIdx cur wHashOpt comp = Constr 0 [res, I sIdx, cur, wHashOpt, boolD comp]

sourceV1D :: Integer -> Integer -> Integer -> ByteString -> Data
sourceV1D fieldIdx itemIdx lang sh = Constr 0 [I fieldIdx, I itemIdx, B "\x00", I lang, B sh, I 16, B preRootA]

selectionV1D :: Data -> Data -> Data
selectionV1D src proof = Constr 0 [src, proof]

-- Fixtures --------------------------------------------------------------------

txBasic, txEmptySpend, txEmptyWit, txMalfWit, txChunkedWit :: TxFixture
txBasic = mkTxFixture baseBody {bScriptWits = [witNative, witV3, witMidgard]}
txEmptySpend = mkTxFixture baseBody {bInputs = [], bScriptWits = [witV3]}
txEmptyWit = mkTxFixture baseBody {bScriptWits = []}
txMalfWit = mkTxFixture baseBody {bScriptWits = [witMalformed]}
txChunkedWit = mkTxFixture baseBody {bScriptWits = [witChunked]}

accSub :: Data
accSub = acceptedSubject txBasic.tfTxId

-- Family entry cases ----------------------------------------------------------

familyEntryParams :: CurrencySymbol -> [Data]
familyEntryParams thread =
  [ B spendScanHash
  , B mintGrammarHash
  , B (symbolBytes thread)
  , B fpH
  ]

familyEntryCases :: [Case]
familyEntryCases =
  let name = BS.pack cat4 <> hash28 0x71
      params = familyEntryParams threadCs
      mkRed inIdx outIdx probeD openD = Constr 1 [Constr 0 [I inIdx, I outIdx, probeD, openD]]
      mkTx refs inSt outTarget outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , referenceInputs = refs
          , signatories = [prover]
          }
      run label expect refs inSt outTarget outSt probeD openD =
        let tx = mkTx refs inSt outTarget outSt
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress outTarget) tx) probeD openD)
      srcIdx = sourceIndexD preRootA 3
      bNonEmpty = boundV1D accSub txBasic.tfCompactNormal False preRootA
      biNonEmpty = boundIndexD bNonEmpty srcIdx
      cpSpend0 = walkCpAt txBasic.tfTxId 0 txBasic.tfSpec.bInputs 0
      curSpend0 = cursorD bNonEmpty 0 1 (walkDigest cpSpend0)
      stNonEmpty = allPurposesStateD curSpend0 srcIdx (factsD 0 (some (B hashV3)) False) False
      openSpendInline = bodyOpening txBasic.tfCompactNormal (inlineC (txBasic.tfFields !! 0))
      openSpendRaw = bodyOpening txBasic.tfCompactNormal (rawC 0)
      rawSpendRef = rawIn 0 (B (txBasic.tfFields !! 0))
      -- Empty spend field -> routes straight to mint_grammar_hash with complete = True
      bEmpty = boundV1D (acceptedSubject txEmptySpend.tfTxId) txEmptySpend.tfCompactNormal False preRootA
      biEmpty = boundIndexD bEmpty srcIdx
      cpSpendEmpty = walkCpAt txEmptySpend.tfTxId 0 [] 0
      curSpendEmpty = cursorD bEmpty 0 1 (walkDigest cpSpendEmpty)
      stEmpty = allPurposesStateD curSpendEmpty srcIdx (factsD 0 (some (B hashV3)) False) True
      openEmptyInline = bodyOpening txEmptySpend.tfCompactNormal (inlineC (txEmptySpend.tfFields !! 0))
      baseTx = mkTx [] biNonEmpty spendScanHash stNonEmpty
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseTx
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress spendScanHash) tx)
             in mkRed i o (B hashV3) openSpendInline
          )
   in [ run "non-empty spend field (tier-1 inline) -> spend_scan_hash" Accept [] biNonEmpty spendScanHash stNonEmpty (B hashV3) openSpendInline
      , run "non-empty spend field (tier-2 raw) -> spend_scan_hash" Accept [rawSpendRef] biNonEmpty spendScanHash stNonEmpty (B hashV3) openSpendRaw
      , run "empty spend field -> mint_grammar_hash (complete=True)" Accept [] biEmpty mintGrammarHash stEmpty (B hashV3) openEmptyInline
      , -- Rejections
        run "non-empty spend field routed to mint_grammar_hash refused" Reject [] biNonEmpty mintGrammarHash stNonEmpty (B hashV3) openSpendInline
      , run "empty spend field routed to spend_scan_hash refused" Reject [] biEmpty spendScanHash stEmpty (B hashV3) openEmptyInline
      , run "wrong probe hash written to output datum refused" Reject [] biNonEmpty spendScanHash (allPurposesStateD curSpend0 srcIdx (factsD 0 (some (B hashNative)) False) False) (B hashV3) openSpendInline
      , run "non-bytes probe in redeemer refused" Reject [] biNonEmpty spendScanHash (allPurposesStateD curSpend0 srcIdx (factsD 0 (some (I 7)) False) False) (I 7) openSpendInline
      , run "wrong tx opening refused" Reject [] biNonEmpty spendScanHash stNonEmpty (B hashV3) openEmptyInline
      , -- ShapeOnly
        spend params "Args with fifth field" (ShapeOnly "all four family_entry fields are read and checked as before; the trailing field is unread") baseTx (Constr 1 [Constr 0 [I 0, I 0, B hashV3, openSpendInline, I 9]])
      , spend params "Args under constructor 1" (ShapeOnly "Args is a one-constructor record with no arm to select") baseTx (Constr 1 [Constr 1 [I 0, I 0, B hashV3, openSpendInline]])
      ]
        <> cancelCases familyEntryParams name (some biNonEmpty)
        <> continueSkeleton

-- Witness entry cases ---------------------------------------------------------

witnessEntryParams :: CurrencySymbol -> [Data]
witnessEntryParams thread =
  [ B witnessGrammarHash
  , B (symbolBytes thread)
  , B fpH
  ]

witnessEntryCases :: [Case]
witnessEntryCases =
  let name = BS.pack cat4 <> hash28 0x72
      params = witnessEntryParams threadCs
      mkRed inIdx outIdx sIdxD openD = Constr 1 [Constr 0 [I inIdx, I outIdx, sIdxD, openD]]
      mkTx refs inSt outTarget outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , referenceInputs = refs
          , signatories = [prover]
          }
      run label expect refs inSt outTarget outSt sIdxD openD =
        let tx = mkTx refs inSt outTarget outSt
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress outTarget) tx) sIdxD openD)
      srcIdx = sourceIndexD preRootA 3
      facts = factsD 1 (some (B hashV3)) False
      bBasic = boundV1D accSub txBasic.tfCompactNormal False preRootA
      inScanDone = allPurposesStateD (cursorD bBasic 2 1 (bytes 32 0xaa)) srcIdx facts True
      inScanIncomplete = allPurposesStateD (cursorD bBasic 2 1 (bytes 32 0xaa)) srcIdx facts False
      inScanWrongField = allPurposesStateD (cursorD bBasic 3 1 (bytes 32 0xaa)) srcIdx facts True
      resBasic = resultV1D bBasic srcIdx facts
      cp6Init = grammarCpAt txBasic.tfTxId 6 txBasic.tfSpec.bScriptWits 0
      cur6Init = cursorD bBasic 6 0 (grammarDigest cp6Init)
      outWalk idx = walkStateD resBasic idx cur6Init none False
      open6Inline = witnessOpening txBasic.tfCompactNormal txBasic.tfWitnessSetData (inlineC (txBasic.tfFields !! 6))
      open6Raw = witnessOpening txBasic.tfCompactNormal txBasic.tfWitnessSetData (rawC 0)
      raw6Ref = rawIn 0 (B (txBasic.tfFields !! 6))
      -- Chunked field 6
      bChunk = boundV1D (acceptedSubject txChunkedWit.tfTxId) txChunkedWit.tfCompactNormal False preRootA
      inScanChunk = allPurposesStateD (cursorD bChunk 2 1 (bytes 32 0xaa)) srcIdx facts True
      resChunk = resultV1D bChunk srcIdx facts
      cp6Chunk = grammarCpAt txChunkedWit.tfTxId 6 txChunkedWit.tfSpec.bScriptWits 0
      cur6Chunk = cursorD bChunk 6 0 (grammarDigest cp6Chunk)
      outWalkChunk = walkStateD resChunk 0 cur6Chunk none False
      (chunkRefs, chunkCarr) = fixtureChunkedRefs txChunkedWit 6
      open6Chunk = witnessOpening txChunkedWit.tfCompactNormal txChunkedWit.tfWitnessSetData chunkCarr
      baseTx = mkTx [] inScanDone witnessGrammarHash (outWalk 1)
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseTx
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress witnessGrammarHash) tx)
             in mkRed i o (I 1) open6Inline
          )
   in [ run "completed all-purposes scan opens field 6 (tier-1 inline) -> witness_grammar" Accept [] inScanDone witnessGrammarHash (outWalk 1) (I 1) open6Inline
      , run "completed all-purposes scan opens field 6 (tier-2 raw) -> witness_grammar" Accept [raw6Ref] inScanDone witnessGrammarHash (outWalk 1) (I 1) open6Raw
      , run "completed all-purposes scan opens field 6 (tier-3 chunked) -> witness_grammar" Accept chunkRefs inScanChunk witnessGrammarHash outWalkChunk (I 0) open6Chunk
      , -- Rejections
        run "incomplete all-purposes scan refused" Reject [] inScanIncomplete witnessGrammarHash (outWalk 1) (I 1) open6Inline
      , run "all-purposes scan at field 3 instead of 2 refused" Reject [] inScanWrongField witnessGrammarHash (outWalk 1) (I 1) open6Inline
      , run "non-integer script_index refused" Reject [] inScanDone witnessGrammarHash (Constr 0 [resBasic, B "\x01", cur6Init, none, boolD False]) (B "\x01") open6Inline
      , run "wrong target hash refused" Reject [] inScanDone witnessScanHash (outWalk 1) (I 1) open6Inline
      , run "mismatched witness opening refused" Reject [] inScanDone witnessGrammarHash (outWalk 1) (I 1) (witnessOpening txEmptyWit.tfCompactNormal txEmptyWit.tfWitnessSetData (inlineC (txEmptyWit.tfFields !! 6)))
      , -- ShapeOnly
        spend params "Args with fifth field" (ShapeOnly "all four witness_entry fields are read and checked as before; the trailing field is unread") baseTx (Constr 1 [Constr 0 [I 0, I 0, I 1, open6Inline, I 9]])
      , spend params "Args under constructor 1" (ShapeOnly "Args is a one-constructor record with no arm to select") baseTx (Constr 1 [Constr 1 [I 0, I 0, I 1, open6Inline]])
      ]
        <> cancelCases witnessEntryParams name (some inScanDone)
        <> continueSkeleton

-- Witness grammar cases -------------------------------------------------------

witnessGrammarParams :: CurrencySymbol -> [Data]
witnessGrammarParams thread =
  [ B witnessScanHash
  , B (symbolBytes thread)
  , B fpH
  ]

witnessGrammarCases :: [Case]
witnessGrammarCases =
  let name = BS.pack cat4 <> hash28 0x73
      params = witnessGrammarParams threadCs
      mkRed inIdx outIdx openD cpBytes budget =
        Constr 1 [Constr 0 [I inIdx, I outIdx, openD, B cpBytes, I budget]]
      mkTx refs inSt outTarget outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , referenceInputs = refs
          , signatories = [prover]
          }
      run label expect refs inSt outTarget outSt openD cpBytes budget =
        let tx = mkTx refs inSt outTarget outSt
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress outTarget) tx) openD cpBytes budget)
      srcIdx = sourceIndexD preRootA 3
      facts = factsD 1 (some (B hashV3)) False
      bBasic = boundV1D accSub txBasic.tfCompactNormal False preRootA
      resBasic = resultV1D bBasic srcIdx facts
      wits = txBasic.tfSpec.bScriptWits
      gCp0 = grammarCpAt txBasic.tfTxId 6 wits 0
      gCp1 = grammarCpAt txBasic.tfTxId 6 wits 1
      wCp0 = walkCpAt txBasic.tfTxId 6 wits 0
      stCert0 = walkStateD resBasic 1 (cursorD bBasic 6 0 (grammarDigest gCp0)) none False
      stCert1 = walkStateD resBasic 1 (cursorD bBasic 6 0 (grammarDigest gCp1)) none False
      stWalk0 = walkStateD resBasic 1 (cursorD bBasic 6 1 (walkDigest wCp0)) none False
      open6 = witnessOpening txBasic.tfCompactNormal txBasic.tfWitnessSetData (inlineC (txBasic.tfFields !! 6))
      -- Empty field 6 -> finishes immediately to Walking with complete = True
      bEmpty = boundV1D (acceptedSubject txEmptyWit.tfTxId) txEmptyWit.tfCompactNormal False preRootA
      resEmpty = resultV1D bEmpty srcIdx facts
      gCpEmpty = grammarCpAt txEmptyWit.tfTxId 6 [] 0
      wCpEmpty = walkCpAt txEmptyWit.tfTxId 6 [] 0
      stEmptyCert = walkStateD resEmpty 0 (cursorD bEmpty 6 0 (grammarDigest gCpEmpty)) none False
      stEmptyWalk = walkStateD resEmpty 0 (cursorD bEmpty 6 1 (walkDigest wCpEmpty)) none True
      openEmpty = witnessOpening txEmptyWit.tfCompactNormal txEmptyWit.tfWitnessSetData (inlineC (txEmptyWit.tfFields !! 6))
      -- Chunked field 6
      bChunk = boundV1D (acceptedSubject txChunkedWit.tfTxId) txChunkedWit.tfCompactNormal False preRootA
      resChunk = resultV1D bChunk srcIdx facts
      gCpChunk = grammarCpAt txChunkedWit.tfTxId 6 txChunkedWit.tfSpec.bScriptWits 0
      wCpChunk = walkCpAt txChunkedWit.tfTxId 6 txChunkedWit.tfSpec.bScriptWits 0
      stChunkCert = walkStateD resChunk 0 (cursorD bChunk 6 0 (grammarDigest gCpChunk)) none False
      stChunkWalk = walkStateD resChunk 0 (cursorD bChunk 6 1 (walkDigest wCpChunk)) none False
      (chunkRefs, chunkCarr) = fixtureChunkedRefs txChunkedWit 6
      openChunk = witnessOpening txChunkedWit.tfCompactNormal txChunkedWit.tfWitnessSetData chunkCarr
      baseTx = mkTx [] stCert0 witnessScanHash stWalk0
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseTx
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress witnessScanHash) tx)
             in mkRed i o open6 gCp0 16
          )
   in [ run "partial grammar batch (budget 1) -> self-loop Certifying" Accept [] stCert0 ownScript stCert1 open6 gCp0 1
      , run "final grammar batch (from item 1, budget 2) -> witness_scan Walking" Accept [] stCert1 witnessScanHash stWalk0 open6 gCp1 2
      , run "single full batch (budget 16) -> witness_scan Walking" Accept [] stCert0 witnessScanHash stWalk0 open6 gCp0 16
      , run "empty field 6 grammar finishes -> witness_scan Walking (complete=True)" Accept [] stEmptyCert witnessScanHash stEmptyWalk openEmpty gCpEmpty 1
      , run "tier-3 chunked field 6 grammar -> witness_scan Walking" Accept chunkRefs stChunkCert witnessScanHash stChunkWalk openChunk gCpChunk 1
      , -- Rejections
        run "budget 0 refused" Reject [] stCert0 ownScript stCert0 open6 gCp0 0
      , run "budget 17 (> scanBatch 16) refused" Reject [] stCert0 witnessScanHash stWalk0 open6 gCp0 17
      , run "cursor already Walking refused" Reject [] stWalk0 witnessScanHash stWalk0 open6 gCp0 1
      , run "wrong field_index (8 instead of 6) in cursor refused" Reject [] (walkStateD resBasic 1 (cursorD bBasic 8 0 (grammarDigest gCp0)) none False) witnessScanHash stWalk0 open6 gCp0 16
      , run "partial batch routed to witness_scan refused" Reject [] stCert0 witnessScanHash stCert1 open6 gCp0 1
      , run "completed batch routed to ownScript refused" Reject [] stCert0 ownScript stWalk0 open6 gCp0 16
      , run "wrong checkpoint bytes refused" Reject [] stCert0 witnessScanHash stWalk0 open6 gCp1 16
      , -- ShapeOnly
        spend params "Args with sixth field" (ShapeOnly "all five witness_grammar fields are read and checked as before; the trailing field is unread") baseTx (Constr 1 [Constr 0 [I 0, I 0, open6, B gCp0, I 16, I 9]])
      , spend params "Args under constructor 1" (ShapeOnly "Args is a one-constructor record with no arm to select") baseTx (Constr 1 [Constr 1 [I 0, I 0, open6, B gCp0, I 16]])
      ]
        <> cancelCases witnessGrammarParams name (some stCert0)
        <> continueSkeleton

-- Witness scan cases ----------------------------------------------------------

witnessScanParams :: CurrencySymbol -> [Data]
witnessScanParams thread =
  [ B termHash
  , B (symbolBytes thread)
  , B fpH
  ]

witnessScanCases :: [Case]
witnessScanCases =
  let name = BS.pack cat4 <> hash28 0x74
      params = witnessScanParams threadCs
      mkRed inIdx outIdx openD cpBytes budget =
        Constr 1 [Constr 0 [I inIdx, I outIdx, openD, B cpBytes, I budget]]
      mkTx refs inSt outTarget outSt =
        emptyTx
          { inputs = [threadIn name (stepDatum (some inSt))]
          , outputs = [nextOut outTarget name (stepDatum (some outSt))]
          , referenceInputs = refs
          , signatories = [prover]
          }
      run label expect refs inSt outTarget outSt openD cpBytes budget =
        let tx = mkTx refs inSt outTarget outSt
         in spend params label expect tx (mkRed (inputAt tx) (outputAtAddr (scriptAddress outTarget) tx) openD cpBytes budget)
      srcIdx = sourceIndexD preRootA 3
      facts = factsD 1 (some (B hashV3)) False
      bBasic = boundV1D accSub txBasic.tfCompactNormal False preRootA
      resBasic = resultV1D bBasic srcIdx facts
      wits = txBasic.tfSpec.bScriptWits
      wCp0 = walkCpAt txBasic.tfTxId 6 wits 0
      wCp1 = walkCpAt txBasic.tfTxId 6 wits 1
      wCp2 = walkCpAt txBasic.tfTxId 6 wits 2
      stAt target i wHash comp = walkStateD resBasic target (cursorD bBasic 6 1 (walkDigest (walkCpAt txBasic.tfTxId 6 wits i))) wHash comp
      open6 = witnessOpening txBasic.tfCompactNormal txBasic.tfWitnessSetData (inlineC (txBasic.tfFields !! 6))
      -- Empty field 6 (already exhausted)
      bEmpty = boundV1D (acceptedSubject txEmptyWit.tfTxId) txEmptyWit.tfCompactNormal False preRootA
      resEmpty = resultV1D bEmpty srcIdx facts
      wCpEmpty = walkCpAt txEmptyWit.tfTxId 6 [] 0
      stEmpty = walkStateD resEmpty 0 (cursorD bEmpty 6 1 (walkDigest wCpEmpty)) none True
      openEmpty = witnessOpening txEmptyWit.tfCompactNormal txEmptyWit.tfWitnessSetData (inlineC (txEmptyWit.tfFields !! 6))
      -- Malformed script at index 0
      bMalf = boundV1D (acceptedSubject txMalfWit.tfTxId) txMalfWit.tfCompactNormal False preRootA
      resMalf = resultV1D bMalf srcIdx facts
      wCpMalf0 = walkCpAt txMalfWit.tfTxId 6 txMalfWit.tfSpec.bScriptWits 0
      wCpMalf1 = walkCpAt txMalfWit.tfTxId 6 txMalfWit.tfSpec.bScriptWits 1
      stMalf0 = walkStateD resMalf 0 (cursorD bMalf 6 1 (walkDigest wCpMalf0)) none False
      stMalf1 = walkStateD resMalf 0 (cursorD bMalf 6 1 (walkDigest wCpMalf1)) (some (B hashV3)) True
      openMalf = witnessOpening txMalfWit.tfCompactNormal txMalfWit.tfWitnessSetData (inlineC (txMalfWit.tfFields !! 6))
      -- Chunked field 6
      bChunk = boundV1D (acceptedSubject txChunkedWit.tfTxId) txChunkedWit.tfCompactNormal False preRootA
      resChunk = resultV1D bChunk srcIdx facts
      wCpChunk0 = walkCpAt txChunkedWit.tfTxId 6 txChunkedWit.tfSpec.bScriptWits 0
      wCpChunk1 = walkCpAt txChunkedWit.tfTxId 6 txChunkedWit.tfSpec.bScriptWits 1
      stChunk0 = walkStateD resChunk 0 (cursorD bChunk 6 1 (walkDigest wCpChunk0)) none False
      stChunk1 = walkStateD resChunk 0 (cursorD bChunk 6 1 (walkDigest wCpChunk1)) (some (B hashChunked)) True
      (chunkRefs, chunkCarr) = fixtureChunkedRefs txChunkedWit 6
      openChunk = witnessOpening txChunkedWit.tfCompactNormal txChunkedWit.tfWitnessSetData chunkCarr
      baseTx = mkTx [] (stAt 1 0 none False) termHash (stAt 1 2 (some (B hashV3)) False)
      continueSkeleton =
        continueCases
          "continue"
          params
          threadCs
          name
          baseTx
          (\edit tx ->
            let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress termHash) tx)
             in mkRed i o open6 wCp0 16
          )
   in [ run "hit native script at index 0 -> terminal (stops early, complete=False)" Accept [] (stAt 0 0 none False) termHash (stAt 0 1 (some (B hashNative)) False) open6 wCp0 16
      , run "skip index 0 (budget 1) -> self-loop" Accept [] (stAt 1 0 none False) ownScript (stAt 1 1 none False) open6 wCp0 1
      , run "resume at index 1, hit PlutusV3 -> terminal (complete=False)" Accept [] (stAt 1 1 none False) termHash (stAt 1 2 (some (B hashV3)) False) open6 wCp1 1
      , run "single batch hits PlutusV3 at index 1 -> terminal (complete=False)" Accept [] (stAt 1 0 none False) termHash (stAt 1 2 (some (B hashV3)) False) open6 wCp0 16
      , run "hit last item (MidgardV1 at index 2) -> terminal (complete=True)" Accept [] (stAt 2 0 none False) termHash (stAt 2 3 (some (B hashMidgard)) True) open6 wCp0 16
      , run "exhaust field before out-of-range script_index 5 -> terminal (witness_hash=None, complete=True)" Accept [] (stAt 5 0 none False) termHash (stAt 5 3 none True) open6 wCp0 16
      , run "exhaust field for negative script_index -1 -> terminal (witness_hash=None, complete=True)" Accept [] (stAt (-1) 0 none False) termHash (stAt (-1) 3 none True) open6 wCp0 16
      , run "budget 0 on unfinished walk -> self-loop no-op" Accept [] (stAt 1 0 none False) ownScript (stAt 1 0 none False) open6 wCp0 0
      , run "empty field 6 (already complete) -> terminal" Accept [] stEmpty termHash stEmpty openEmpty wCpEmpty 1
      , run "tier-3 chunked field 6 hits PlutusV3 -> terminal" Accept chunkRefs stChunk0 termHash stChunk1 openChunk wCpChunk0 1
      , -- Rejections
        run "budget 17 (> scanBatch 16) refused" Reject [] (stAt 1 0 none False) termHash (stAt 1 2 (some (B hashV3)) False) open6 wCp0 17
      , run "cursor still Certifying refused" Reject [] (walkStateD resBasic 1 (cursorD bBasic 6 0 (walkDigest wCp0)) none False) termHash (stAt 1 2 (some (B hashV3)) False) open6 wCp0 16
      , run "wrong witness hash written refused" Reject [] (stAt 1 0 none False) termHash (stAt 1 2 (some (B hashNative)) False) open6 wCp0 16
      , run "unfinished step routed to terminal refused" Reject [] (stAt 1 0 none False) termHash (stAt 1 1 none False) open6 wCp0 1
      , run "finished hit routed to ownScript refused" Reject [] (stAt 1 0 none False) ownScript (stAt 1 2 (some (B hashV3)) False) open6 wCp0 16
      , run "malformed versioned script at target index fails decode" Reject [] stMalf0 termHash stMalf1 openMalf wCpMalf0 1
      , run "wrong checkpoint bytes refused" Reject [] (stAt 1 0 none False) termHash (stAt 1 2 (some (B hashV3)) False) open6 wCp2 16
      , -- ShapeOnly
        spend params "Args with sixth field" (ShapeOnly "all five witness_scan fields are read and checked as before; the trailing field is unread") baseTx (Constr 1 [Constr 0 [I 0, I 0, open6, B wCp0, I 16, I 9]])
      , spend params "Args under constructor 1" (ShapeOnly "Args is a one-constructor record with no arm to select") baseTx (Constr 1 [Constr 1 [I 0, I 0, open6, B wCp0, I 16]])
      ]
        <> cancelCases witnessScanParams name (some (stAt 1 0 none False))
        <> continueSkeleton

-- Terminal cases --------------------------------------------------------------

terminalParams :: Roles -> [Data]
terminalParams r = [B (symbolBytes r.proofPolicy), toData r.proofAddress, B (symbolBytes r.threadPolicy)]

terminalCases :: [Case]
terminalCases =
  let name = BS.pack cat4 <> hash28 0x75
      params = terminalParams roles
      proofPurpose = Minting roles.proofPolicy
      srcWit1 = sourceV1D 6 1 3 hashV3
      srcWit0SameHash = sourceV1D 6 0 3 hashV3
      srcRefSameHash = sourceV1D 1 0 3 hashV3
      srcNative0 = sourceV1D 6 0 0 hashNative
      (root1Selected, proof1Selected) = oneLeafMpfRaw hashV3 srcWit1
      (root1ShadowWit, proof1ShadowWit) = oneLeafMpfRaw hashV3 srcWit0SameHash
      (root1ShadowRef, proof1ShadowRef) = oneLeafMpfRaw hashV3 srcRefSameHash
      (root2, proof2V3, _proof2Nat) = twoLeafMpfRaw (hashV3, srcWit1) (hashNative, srcNative0)
      mkState subj netMismatch root sIdx probeOpt reached wHashOpt comp =
        let b = boundV1D subj txBasic.tfCompactNormal netMismatch preRootA
            res = resultV1D b (sourceIndexD root 1) (factsD 1 probeOpt reached)
            cur = cursorD b 6 1 (bytes 32 0xbb)
         in walkStateD res sIdx cur wHashOpt comp
      mkRed i o p selOpt = Constr 1 [Constr 0 [I i, I o, I p, selOpt]]
      mkRedTx tx selOpt = mkRed (inputAt tx) (outputAtAddr roles.proofAddress tx) (redeemerAt tx proofPurpose) selOpt
      run label expect st selOpt =
        let tx = finalizeBaseTx name (some st) []
         in spend params label expect tx (mkRedTx tx selOpt)
      selSelected1 = some (selectionV1D srcWit1 proof1Selected)
      selShadowWit = some (selectionV1D srcWit0SameHash proof1ShadowWit)
      selShadowRef = some (selectionV1D srcRefSameHash proof1ShadowRef)
      selSelected2 = some (selectionV1D srcWit1 proof2V3)
      -- Subjects
      subjAcc = accSub
      subjForValid = forcedSubject txBasic.tfTxId forcedKeyBytes Nothing
      subjRejSame = forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr unusedScriptWitnessReasonTag [I 1]))
      subjRejEarlierWit = forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr unusedScriptWitnessReasonTag [I 0]))
      subjRejLaterWit = forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr unusedScriptWitnessReasonTag [I 2]))
      subjRejUnusedRed = forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 34 [I 0]))
      subjRejExecFalse = forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 38 [I 0, I 0]))
      subjRejSihMismatch = forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 39 []))
      subjRejNetMismatch = forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 5 []))
      subjRejSignerMissing = forcedSubject txBasic.tfTxId forcedKeyBytes (Just (Constr 8 [I 0]))
      badSubj = Constr 0 [I 2, I 0, I 0, B txBasic.tfTxId, B "", none]
      -- States
      stAccUnused = mkState subjAcc False root1Selected 1 (some (B hashV3)) False (some (B hashV3)) False
      stAccUnused2 = mkState subjAcc False root2 1 (some (B hashV3)) False (some (B hashV3)) False
      stAccUsed = mkState subjAcc False root1Selected 1 (some (B hashV3)) True (some (B hashV3)) False
      stAccShadowWit = mkState subjAcc False root1ShadowWit 1 none True (some (B hashV3)) False
      stAccShadowRef = mkState subjAcc False root1ShadowRef 1 (some (B hashNative)) True (some (B hashV3)) False
      stAccAbsent = mkState subjAcc False root1Selected 5 (some (B hashV3)) False none True
      stForValidUnused = mkState subjForValid False root1Selected 1 (some (B hashV3)) False (some (B hashV3)) False
      stRejSameUsed = mkState subjRejSame False root1Selected 1 (some (B hashV3)) True (some (B hashV3)) False
      stRejSameAbsent = mkState subjRejSame False root1Selected 1 (some (B hashV3)) False none True
      stRejSameUnused = mkState subjRejSame False root1Selected 1 (some (B hashV3)) False (some (B hashV3)) False
      stRejSameShadow = mkState subjRejSame False root1ShadowWit 1 none False (some (B hashV3)) False
      -- Precedence on other recorded rejection reasons
      stOtherLaterWit = mkState subjRejLaterWit False root1Selected 1 (some (B hashV3)) False (some (B hashV3)) False
      stOtherUnusedRed = mkState subjRejUnusedRed False root1Selected 1 (some (B hashV3)) False (some (B hashV3)) False
      stOtherExecFalse = mkState subjRejExecFalse False root1Selected 1 (some (B hashV3)) False (some (B hashV3)) False
      stOtherSihMismatch = mkState subjRejSihMismatch False root1Selected 1 (some (B hashV3)) False (some (B hashV3)) False
      stOtherEarlierWit = mkState subjRejEarlierWit False root1Selected 1 (some (B hashV3)) False (some (B hashV3)) False
      stOtherNetPhase2 = mkState subjRejNetMismatch True root1Selected 1 (some (B hashV3)) False (some (B hashV3)) False
      stOtherNetPhase8 = mkState subjRejNetMismatch False root1Selected 1 (some (B hashV3)) False (some (B hashV3)) False
      stOtherSigner = mkState subjRejSignerMissing False root1Selected 1 (some (B hashV3)) False (some (B hashV3)) False
      stOtherLaterButUsed = mkState subjRejSihMismatch False root1Selected 1 (some (B hashV3)) True (some (B hashV3)) False
      stOtherLaterNegIdx = mkState subjRejSihMismatch False root1ShadowWit (-1) none False (some (B hashV3)) False
      -- Error states
      stWrongProbe = mkState subjAcc False root1Selected 1 (some (B hashNative)) False (some (B hashV3)) False
      stNoProbe = mkState subjAcc False root1Selected 1 none False (some (B hashV3)) False
      stBadSubj = mkState badSubj False root1Selected 1 (some (B hashV3)) False (some (B hashV3)) False
      baseTx = finalizeBaseTx name (some stAccUnused) []
      absentTx = finalizeBaseTx name (some stRejSameAbsent) []
      finChecks = finalizeChecks params name (some stAccUnused) [] (\i o p -> mkRed i o p selSelected1)
   in [ run "accepted + selected witness unreached (1-leaf MPF) convicts" Accept stAccUnused selSelected1
      , run "accepted + selected witness unreached (2-leaf MPF) convicts" Accept stAccUnused2 selSelected2
      , run "accepted + shadowed by earlier witness (field 6, item 0) convicts" Accept stAccShadowWit selShadowWit
      , run "accepted + shadowed by reference script (field 1, item 0) convicts" Accept stAccShadowRef selShadowRef
      , run "forced valid + selected witness unreached convicts" Accept stForValidUnused selSelected1
      , run "forced UnusedScriptWitness(1) + witness actually used convicts" Accept stRejSameUsed selSelected1
      , run "forced UnusedScriptWitness(1) + witness absent (None) convicts" Accept stRejSameAbsent none
      , run "forced later UnusedScriptWitness(2) + witness 1 unused convicts" Accept stOtherLaterWit selSelected1
      , run "forced later UnusedRedeemer(0) + witness 1 unused convicts" Accept stOtherUnusedRed selSelected1
      , run "forced later ExecutionNativeScriptFalse + witness 1 unused convicts" Accept stOtherExecFalse selSelected1
      , run "forced later ScriptIntegrityHashMismatch + witness 1 unused convicts" Accept stOtherSihMismatch selSelected1
      , -- Rejections (honest outcomes)
        run "honest accepted + witness used refused" Reject stAccUsed selSelected1
      , run "honest accepted + witness absent refused" Reject stAccAbsent none
      , run "honest forced UnusedScriptWitness(1) + witness unused refused" Reject stRejSameUnused selSelected1
      , run "honest forced UnusedScriptWitness(1) + witness shadowed refused" Reject stRejSameShadow selShadowWit
      , run "honest forced earlier UnusedScriptWitness(0) refused" Reject stOtherEarlierWit selSelected1
      , run "honest forced earlier NetworkIdMismatch (phase 2, mismatch=True) refused" Reject stOtherNetPhase2 selSelected1
      , run "honest forced earlier NetworkIdMismatch (phase 8 non-audit, mismatch=False) refused" Reject stOtherNetPhase8 selSelected1
      , run "honest forced earlier RequiredSignerUnsigned (phase 4) refused" Reject stOtherSigner selSelected1
      , run "forced later reason + witness actually used refused" Reject stOtherLaterButUsed selSelected1
      , -- Rejections (guards & proofs)
        run "missing selection when witness_hash is Some refused" Reject stAccUnused none
      , run "wrong MPF proof refused" Reject stAccUnused selSelected2
      , run "wrong source in MPF proof refused" Reject stAccUnused selShadowWit
      , run "probe mismatch when witness is selected source refused" Reject stWrongProbe selSelected1
      , run "probe None when witness is selected source refused" Reject stNoProbe selSelected1
      , run "negative script_index on other-reason path refused by first_fault" Reject stOtherLaterNegIdx selShadowWit
      , run "forged non-canonical subject refused" Reject stBadSubj selSelected1
      , -- ShapeOnly
        spend params "Args with fifth field" (ShapeOnly "all four terminal fields are read and checked as before; the trailing field is unread") baseTx (Constr 1 [Constr 0 [I (inputAt baseTx), I (outputAtAddr roles.proofAddress baseTx), I (redeemerAt baseTx proofPurpose), selSelected1, I 9]])
      , spend params "Args under constructor 1" (ShapeOnly "Args is a one-constructor record with no arm to select") baseTx (Constr 1 [Constr 1 [I (inputAt baseTx), I (outputAtAddr roles.proofAddress baseTx), I (redeemerAt baseTx proofPurpose), selSelected1]])
      , spend params "non-Option selection when witness_hash is None" (ShapeOnly "unused_v1 returns False immediately when witness_hash is None and never reads selection") absentTx (Constr 1 [Constr 0 [I (inputAt absentTx), I (outputAtAddr roles.proofAddress absentTx), I (redeemerAt absentTx proofPurpose), I 99]])
      ]
        <> finChecks
        <> cancelCases (\t -> terminalParams roles {threadPolicy = t}) name (some stAccUnused)

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "unused_script_witness"
    [ differentialPort ledger "fraud_proofs/unused_script_witness/family_entry.main.spend" familyEntryCases
    , differentialPort ledger "fraud_proofs/unused_script_witness/family_entry.main.else" (purposeCases (familyEntryParams threadCs))
    , differentialPort ledger "fraud_proofs/unused_script_witness/witness_entry.main.spend" witnessEntryCases
    , differentialPort ledger "fraud_proofs/unused_script_witness/witness_entry.main.else" (purposeCases (witnessEntryParams threadCs))
    , differentialPort ledger "fraud_proofs/unused_script_witness/witness_grammar.main.spend" witnessGrammarCases
    , differentialPort ledger "fraud_proofs/unused_script_witness/witness_grammar.main.else" (purposeCases (witnessGrammarParams threadCs))
    , differentialPort ledger "fraud_proofs/unused_script_witness/witness_scan.main.spend" witnessScanCases
    , differentialPort ledger "fraud_proofs/unused_script_witness/witness_scan.main.else" (purposeCases (witnessScanParams threadCs))
    , differentialPort ledger "fraud_proofs/unused_script_witness/terminal.main.spend" terminalCases
    , differentialPort ledger "fraud_proofs/unused_script_witness/terminal.main.else" (purposeCases (terminalParams roles))
    ]
