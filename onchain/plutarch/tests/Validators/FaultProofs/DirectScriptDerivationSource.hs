{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for all nine @direct_script_derivation/source_*.main@
validators (P050 + P051) against the Aiken build:

* @source_lookup.main@
* @source_start.main@
* @source_resolved.main@
* @source_authenticate.main@
* @source_map.main@
* @source_input_finish.main@
* @source_grammar.main@
* @source_witnesses.main@
* @source_finish.main@
-}
module Validators.FaultProofs.DirectScriptDerivationSource (tests) where

import Data.Bits (shiftR, (.&.))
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

-- Protocol identities & independent Haskell models ----------------------------

srcCat4 :: [Word8]
srcCat4 = [0, 0, 0, 0x3d]

resolvedHash, authHash, mapHash, inputFinishHash, witnessGrammarHash, witnessScanHash, finishHash, otherHash :: ByteString
resolvedHash = hash28 0x51
authHash = hash28 0x52
mapHash = hash28 0x53
inputFinishHash = hash28 0x54
witnessGrammarHash = hash28 0x55
witnessScanHash = hash28 0x56
finishHash = hash28 0x57
otherHash = hash28 0x58

hashA, hashB :: ByteString
hashA = bytes 28 0x22
hashB = bytes 28 0x23

txIdA, txIdB, commA, rootA :: ByteString
txIdA = bytes 32 0x33
txIdB = bytes 32 0x55
commA = bytes 32 0x44
rootA = bytes 32 0x11

cborUint :: Integer -> ByteString
cborUint n
  | n < 0 = error "cborUint negative"
  | n < 24 = BS.singleton (fromInteger n)
  | n < 256 = BS.pack [0x18, fromInteger n]
  | n < 65_536 = "\x19" <> be 2 n
  | n < 4_294_967_296 = "\x1a" <> be 4 n
  | otherwise = "\x1b" <> be 8 n

cborBytes :: ByteString -> ByteString
cborBytes b =
  let n = toInteger (BS.length b)
   in (if n < 24 then BS.singleton (fromInteger (64 + n)) else if n < 256 then BS.pack [0x58, fromInteger n] else "\x59" <> be 2 n) <> b

-- | Canonical @MidgardVersionedScript@ CBOR: @[language_tag, script_bytes]@.
versionedScriptCbor :: Integer -> ByteString -> ByteString
versionedScriptCbor lang scriptBytes = "\x82" <> cborUint lang <> cborBytes scriptBytes

-- | Oversized canonical @MidgardVersionedScript@ (> 15,148 B) for tier-3 chunked carriage.
chunkedWitnessScript :: ByteString
chunkedWitnessScript = versionedScriptCbor 3 (bs 16_000 0xab)

-- | Independent Haskell model of @bounded_item_v1.from_bytes@ (for any length).
boundedItemFromBytes :: Integer -> Integer -> ByteString -> ByteString
boundedItemFromBytes field item raw =
  let chunkSize = 4_095
      chunks
        | BS.null raw = [""]
        | otherwise = go raw
        where
          go b
            | BS.length b <= chunkSize = [b]
            | otherwise = BS.take chunkSize b : go (BS.drop chunkSize b)
      hashChunk idx ch =
        blake ("MidgardBoundedItemChunkV1\x85\x01" <> cborUint field <> cborUint item <> cborUint idx <> cborBytes ch)
      leaves = [hashChunk i c | (i, c) <- zip [0 ..] chunks]
      mergePeaks [] h cur = [(h, cur)]
      mergePeaks ((ph, pHash) : ps) h cur
        | ph == h = mergePeaks ps (h + 1) (blake ("MidgardValidationMerkleBranchV1" <> pHash <> cur))
        | otherwise = (h, cur) : (ph, pHash) : ps
      peaks = foldl (\acc lf -> mergePeaks acc 0 lf) [] leaves
      encPeaks = arrayHeader (length peaks) <> mconcat ["\x82" <> cborUint h <> h32 ph | (h, ph) <- peaks]
      frontierRoot = blake ("MidgardValidationMerkleFrontierV1" <> cborUint (toInteger (length leaves)) <> encPeaks)
   in blake ("MidgardBoundedItemCommitmentV1\x85\x01" <> cborUint field <> cborUint item <> cborUint (toInteger (BS.length raw)) <> h32 frontierRoot)

-- | Independent Haskell model of @source.witness_source_v1@.
witnessSourceD :: Integer -> Integer -> ByteString -> Data
witnessSourceD itemIdx lang scriptBytes =
  let item = versionedScriptCbor lang scriptBytes
      sh = blake224 (BS.cons (fromInteger lang) scriptBytes)
   in Constr
        0
        [ I 6
        , I itemIdx
        , B (serialise (I itemIdx))
        , I lang
        , B sh
        , I (toInteger (BS.length item))
        , B (boundedItemFromBytes 6 itemIdx item)
        ]

-- | Independent Haskell model of @ledger_output_commitment_v1.encode@.
outputDescriptorCbor :: Integer -> Integer -> ByteString
outputDescriptorCbor outIdx lang =
  let summary = "\x83" <> h32 rootA <> "\x01\x01"
      addr = "\x60" <> bytes 28 0x11
      langCbor = if lang == -1 then "\x20" else cborUint lang
      refHash = if lang == -1 then "" else hashA
      refLen = if lang == -1 then 0 else 4
      refComm = if lang == -1 then "" else rootA
   in "\x90\x01"
        <> cborUint outIdx
        <> cborUint 50
        <> h32 rootA
        <> cborBytes addr
        <> cborUint 5_000_000
        <> cborUint 0
        <> h32 rootA
        <> cborUint 5
        <> langCbor
        <> cborBytes refHash
        <> cborUint refLen
        <> cborBytes refComm
        <> summary
        <> summary
        <> summary

-- | Non-minimal descriptor matching @source.test.ak:158-165@ (@output_index = 7@ encoded as @18 07@).
nonMinimalDescriptor7 :: ByteString
nonMinimalDescriptor7 =
  let raw = outputDescriptorCbor 7 0
   in BS.take 2 raw <> "\x18\x07" <> BS.drop 3 raw

-- | Independent checkpoint builders matching §10.3.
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

-- | Tier-3 certificate datum & reference inputs (using @refAt 0x45@ to avoid 'ownRef').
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

-- | Nibble extractor for MPF maximum-fork vector (@source-index.test.ak:209-225@).
nibbleAt :: ByteString -> Int -> Word8
nibbleAt b idx =
  let byte = BS.index b (idx `div` 2)
   in if even idx then byte `shiftR` 4 else byte .&. 0x0f

-- | Independent MPF 2-leaf root & proof builder for distinct keys (for multi-item auth tests).
twoLeafMpf :: (ByteString, ByteString) -> (ByteString, ByteString) -> (ByteString, Data, Data)
twoLeafMpf (k1, v1) (k2, v2) =
  let p1 = blake k1
      p2 = blake k2
      vh1 = blake v1
      vh2 = blake v2
      common = length (takeWhile id [nibbleAt p1 i == nibbleAt p2 i | i <- [0 .. 63]])
      n1 = fromIntegral (nibbleAt p1 common) :: Int
      n2 = fromIntegral (nibbleAt p2 common) :: Int
      nibblesSlice p start len = BS.pack [nibbleAt p (start + j) | j <- [0 .. len - 1]]
      suffixAt p at
        | even at = BS.cons 0xff (BS.drop (at `div` 2) p)
        | otherwise = BS.pack [0x10, nibbleAt p at] <> BS.drop ((at `div` 2) + 1) p
      l1 = blake (suffixAt p1 (common + 1) <> vh1)
      l2 = blake (suffixAt p2 (common + 1) <> vh2)
      nullH = bs 32 0
      slot i
        | i == n1 = l1
        | i == n2 = l2
        | otherwise = nullH
      merkle xs = case xs of
        [x] -> x
        _ -> merkle [blake (a <> b) | (a, b) <- pairs xs]
      pairs (a : b : rs) = (a, b) : pairs rs
      pairs _ = []
      root = blake (nibblesSlice p1 0 common <> merkle [slot i | i <- [0 .. 15]])
      proofFor pOther vhOther = List [Constr 2 [I (toInteger common), B pOther, B vhOther]]
   in (root, proofFor p2 vh2, proofFor p1 vh1)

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

scanStateD :: Data -> Data -> Bool -> Data
scanStateD cur idx comp = Constr 0 [cur, idx, boolD comp]

resolvedInputsD :: Data -> Integer -> [ByteString] -> Data
resolvedInputsD adv firstIdx refs = Constr 0 [adv, I firstIdx, List (B <$> refs)]

resolvedStateD :: ByteString -> Data -> Data
resolvedStateD resumeHash res = Constr 0 [B resumeHash, res]

resumeStateD :: ByteString -> Data -> Data
resumeStateD resumeHash st = Constr 0 [B resumeHash, st]

pendingV1D :: Data -> [Data] -> Data
pendingV1D adv cands = Constr 0 [adv, List cands]

pendingStateD :: ByteString -> Data -> Data
pendingStateD resumeHash pend = Constr 0 [B resumeHash, pend]

sourceD :: Integer -> Integer -> ByteString -> Integer -> ByteString -> Integer -> ByteString -> Data
sourceD fi ii sk lang sh len comm = Constr 0 [I fi, I ii, B sk, I lang, B sh, I len, B comm]

coordD :: Integer -> Integer -> Data
coordD k i = Constr 0 [I k, I i]

purposeV1D :: Data -> ByteString -> Data
purposeV1D coord sh = Constr 0 [coord, B sh, B sh]

selectionV1D :: Data -> Data -> Data -> Data -> Data
selectionV1D b idx coord purpOpt = Constr 0 [b, idx, coord, purpOpt]

sourceSelectionD :: Data -> Data -> Data
sourceSelectionD sel srcOpt = Constr 0 [sel, srcOpt]

witnessArgD :: ByteString -> Data -> Data
witnessArgD descCbor proof = Constr 0 [B descCbor, proof]

firstAdmD :: Data -> Data
firstAdmD proof = Constr 0 [proof]

existingAdmD :: Data -> Data -> Data
existingAdmD prev proof = Constr 1 [prev, proof]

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
    "direct_script_derivation source validators (P050 + P051)"
    [ diffScript ledger "fraud_proofs/direct_script_derivation/source_lookup.main" sourceLookupCases (purposeCases (lookupParams threadCs))
    , diffScript ledger "fraud_proofs/direct_script_derivation/source_start.main" sourceStartCases (purposeCases (startParams threadCs))
    , diffScript ledger "fraud_proofs/direct_script_derivation/source_resolved.main" sourceResolvedCases (purposeCases (resolvedParams threadCs))
    , diffScript ledger "fraud_proofs/direct_script_derivation/source_authenticate.main" sourceAuthCases (purposeCases (authParams threadCs))
    , diffScript ledger "fraud_proofs/direct_script_derivation/source_map.main" sourceMapCases (purposeCases (mapParams threadCs))
    , diffScript ledger "fraud_proofs/direct_script_derivation/source_input_finish.main" sourceInputFinishCases (purposeCases (inputFinishParams threadCs))
    , diffScript ledger "fraud_proofs/direct_script_derivation/source_grammar.main" sourceGrammarCases (purposeCases (grammarParams threadCs))
    , diffScript ledger "fraud_proofs/direct_script_derivation/source_witnesses.main" sourceWitnessesCases (purposeCases (witnessesParams threadCs))
    , diffScript ledger "fraud_proofs/direct_script_derivation/source_finish.main" sourceFinishCases (purposeCases (finishParams threadCs))
    ]

-- =============================================================================
-- 1. source_lookup.main
-- =============================================================================

lookupParams :: CurrencySymbol -> [Data]
lookupParams thread = [B nextHash, B (symbolBytes thread)]

sourceLookupCases :: [Case]
sourceLookupCases =
  [ spend params "valid: present SourceV1 (field 6) -> SourceSelectionV1" Accept presentTx (lookRed 0 0 (some src6) (List []))
  , spend params "valid: present SourceV1 (field 0 ref script) -> SourceSelectionV1" Accept present0Tx (lookRed 0 0 (some src0) (List []))
  , spend params "valid: absent source (None on empty index) -> SourceSelectionV1" Accept absentTx (lookRed 0 0 none (List []))
  , spend params "omitting present source as None refused" Reject omitPresentTx (lookRed 0 0 none (List []))
  , spend params "claiming present source on empty index refused" Reject fakePresentTx (lookRed 0 0 (some src6) (List []))
  , spend params "source.script_hash /= actual.script_hash refused" Reject wrongSrcHashTx (lookRed 0 0 (some srcWrongHash) (List []))
  , spend params "absent purpose (None) refused" Reject noPurposeTx (lookRed 0 0 none (List []))
  , spend params "invalid coordinate kind (4) refused" Reject badKindTx (lookRed 0 0 none (List []))
  , spend params "invalid coordinate index (-1) refused" Reject badIdxTx (lookRed 0 0 none (List []))
  , spend params "actual.coordinate /= selection.coordinate refused" Reject coordMisTx (lookRed 0 0 none (List []))
  , spend params "short script_hash (27 B) refused" Reject shortHashTx (lookRed 0 0 none (List []))
  , spend params "wrong next_step_script_hash refused" Reject wrongNextTx (lookRed 0 0 (some src6) (List []))
  , -- Strict Option<SourceV1> shape checks kept per PORT-STATE.md:789-791
    spend params "strict shape: None with extra field refused" Reject (shapeTx selEmpty (Constr 1 [I 9])) (lookRed 0 0 (Constr 1 [I 9]) (List []))
  , spend params "strict shape: Some with extra trailing field refused" Reject (shapeTx selPresent (Constr 0 [src6, I 9])) (lookRed 0 0 (Constr 0 [src6, I 9]) (List []))
  , spend params "strict shape: Option constructor tag 2 refused" Reject (shapeTx selEmpty (Constr 2 [])) (lookRed 0 0 (Constr 2 []) (List []))
  , spend params "strict shape: SourceV1 wrong constructor tag 1 refused" Reject (badSourceTx (Constr 1 [I 6, I 0, B "\x00", I 3, B hashA, I 4, B commA])) (lookRed 0 0 (some (Constr 1 [I 6, I 0, B "\x00", I 3, B hashA, I 4, B commA])) (List []))
  , spend params "strict shape: SourceV1 extra 8th field refused" Reject (badSourceTx (Constr 0 [I 6, I 0, B "\x00", I 3, B hashA, I 4, B commA, I 9])) (lookRed 0 0 (some (Constr 0 [I 6, I 0, B "\x00", I 3, B hashA, I 4, B commA, I 9])) (List []))
  , spend params "strict shape: SourceV1 missing 7th field refused" Reject (badSourceTx (Constr 0 [I 6, I 0, B "\x00", I 3, B hashA, I 4])) (lookRed 0 0 (some (Constr 0 [I 6, I 0, B "\x00", I 3, B hashA, I 4])) (List []))
  , spend params "strict shape: SourceV1 non-Int field_index refused" Reject (badSourceTx (Constr 0 [B "", I 0, B "\x00", I 3, B hashA, I 4, B commA])) (lookRed 0 0 (some (Constr 0 [B "", I 0, B "\x00", I 3, B hashA, I 4, B commA])) (List []))
  , spend params "strict shape: SourceV1 non-Bytes source_key refused" Reject (badSourceTx (Constr 0 [I 6, I 0, I 0, I 3, B hashA, I 4, B commA])) (lookRed 0 0 (some (Constr 0 [I 6, I 0, I 0, I 3, B hashA, I 4, B commA])) (List []))
  , spend params "strict shape: SourceV1 non-Int language_tag refused" Reject (badSourceTx (Constr 0 [I 6, I 0, B "\x00", B "", B hashA, I 4, B commA])) (lookRed 0 0 (some (Constr 0 [I 6, I 0, B "\x00", B "", B hashA, I 4, B commA])) (List []))
  , spend params "strict shape: SourceV1 non-Bytes item_commitment refused" Reject (badSourceTx (Constr 0 [I 6, I 0, B "\x00", I 3, B hashA, I 4, I 0])) (lookRed 0 0 (some (Constr 0 [I 6, I 0, B "\x00", I 3, B hashA, I 4, I 0])) (List []))
  , spend params "ShapeOnly: LookupArgsV1 extra trailing field" (ShapeOnly "only input_index, output_index, source and proof are read; trailing field is unread") presentTx (Constr 1 [Constr 0 [I 0, I 0, some src6, List [], I 9]])
  , spend params "ShapeOnly: LookupArgsV1 wrong constructor tag" (ShapeOnly "one-constructor LookupArgsV1 record has no arm to select; all four fields (including exact Option<SourceV1> shape) are checked as before") presentTx (Constr 1 [Constr 1 [I 0, I 0, some src6, List []]])
  ]
    <> continueCases "source_lookup" params threadCs tName presentTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in lookRed i o (some src6) (List []))
    <> cancelCases lookupParams tName (some selPresent)
  where
    params = lookupParams threadCs
    tName = BS.pack srcCat4 <> bytes 28 0x01
    lookRed i o s p = Constr 1 [Constr 0 [I i, I o, s, p]]

    b = boundV1D (acceptedSubject rootA) "" False rootA
    c00 = coordD 0 0
    src6 = sourceD 6 0 "\x00" 3 hashA 4 commA
    src0 = sourceD 0 2 (inputItem txIdA 3) 0 hashA 4 commA
    srcWrongHash = sourceD 6 0 "\x00" 3 hashB 4 commA

    idxOf s = sourceIndexD (singleLeafRoot hashA (serialise s)) 1
    idxEmpty = sourceIndexD emptyRoot 0

    selPresent = selectionV1D b (idxOf src6) c00 (some (purposeV1D c00 hashA))
    selPresent0 = selectionV1D b (idxOf src0) c00 (some (purposeV1D c00 hashA))
    selEmpty = selectionV1D b idxEmpty c00 (some (purposeV1D c00 hashA))

    presentTx = stepTx tName [] selPresent nextHash (sourceSelectionD selPresent (some src6))
    present0Tx = stepTx tName [] selPresent0 nextHash (sourceSelectionD selPresent0 (some src0))
    absentTx = stepTx tName [] selEmpty nextHash (sourceSelectionD selEmpty none)
    omitPresentTx = stepTx tName [] selPresent nextHash (sourceSelectionD selPresent none)
    fakePresentTx = stepTx tName [] selEmpty nextHash (sourceSelectionD selEmpty (some src6))
    wrongSrcHashTx = stepTx tName [] selPresent nextHash (sourceSelectionD selPresent (some srcWrongHash))
    noPurposeTx = stepTx tName [] (selectionV1D b idxEmpty c00 none) nextHash (sourceSelectionD (selectionV1D b idxEmpty c00 none) none)
    badKindTx = stepTx tName [] (selectionV1D b idxEmpty (coordD 4 0) (some (purposeV1D (coordD 4 0) hashA))) nextHash (sourceSelectionD (selectionV1D b idxEmpty (coordD 4 0) (some (purposeV1D (coordD 4 0) hashA))) none)
    badIdxTx = stepTx tName [] (selectionV1D b idxEmpty (coordD 0 (-1)) (some (purposeV1D (coordD 0 (-1)) hashA))) nextHash (sourceSelectionD (selectionV1D b idxEmpty (coordD 0 (-1)) (some (purposeV1D (coordD 0 (-1)) hashA))) none)
    coordMisTx = stepTx tName [] (selectionV1D b idxEmpty c00 (some (purposeV1D (coordD 0 1) hashA))) nextHash (sourceSelectionD (selectionV1D b idxEmpty c00 (some (purposeV1D (coordD 0 1) hashA))) none)
    shortHashTx = stepTx tName [] (selectionV1D b idxEmpty c00 (some (purposeV1D c00 (bytes 27 0x22)))) nextHash (sourceSelectionD (selectionV1D b idxEmpty c00 (some (purposeV1D c00 (bytes 27 0x22)))) none)
    wrongNextTx = stepTx tName [] selPresent otherHash (sourceSelectionD selPresent (some src6))
    shapeTx sel optD = stepTx tName [] sel nextHash (sourceSelectionD sel optD)
    badSourceTx badSrc =
      let selBad = selectionV1D b (idxOf badSrc) c00 (some (purposeV1D c00 hashA))
       in stepTx tName [] selBad nextHash (sourceSelectionD selBad (some badSrc))

-- =============================================================================
-- 2. source_start.main
-- =============================================================================

startParams :: CurrencySymbol -> [Data]
startParams thread = [B resolvedHash, B (symbolBytes thread), B fpPolicy]

sourceStartCases :: [Case]
sourceStartCases =
  [ spend params "valid open: non-empty spend inputs (normal, inline) -> complete=False" Accept nonEmptyTx (startRed 0 0 opNonEmpty)
  , spend params "valid open: empty spend inputs (normal, inline) -> complete=True" Accept emptyCaseTx (startRed 0 0 opEmpty)
  , spend params "valid open: forced source_kind=1 (raw ref carriage)" Accept forcedRawTx (startRed 0 0 opForcedRaw)
  , spend params "wrong resolved_script_hash refused" Reject wrongNextTx (startRed 0 0 opNonEmpty)
  , spend params "tampered complete=True on non-empty field refused" Reject badCompTx (startRed 0 0 opNonEmpty)
  , spend params "tampered source_index count=1 refused" Reject badIdxTx (startRed 0 0 opNonEmpty)
  , spend params "witness opening (tag 1) under body anchor refused" Reject nonEmptyTx (startRed 0 0 (witnessOpening tfNorm.tfCompactNormal tfNorm.tfWitnessSetData (inlineC (tfNorm.tfFields !! 0))))
  , spend params "wrong compact bytes refused" Reject nonEmptyTx (startRed 0 0 opEmpty)
  , spend params "thread with None state refused" Reject (nonEmptyTx {inputs = [threadIn tName (stepDatum none)]}) (startRed 0 0 opNonEmpty)
  , spend params "ShapeOnly: StartArgs extra trailing field" (ShapeOnly "only input_index, output_index and opening are read; trailing field is unread") nonEmptyTx (Constr 1 [Constr 0 [I 0, I 0, opNonEmpty, I 9]])
  , spend params "ShapeOnly: StartArgs wrong constructor tag" (ShapeOnly "one-constructor StartArgs record has no arm to select; all three fields are checked as before") nonEmptyTx (Constr 1 [Constr 1 [I 0, I 0, opNonEmpty]])
  ]
    <> continueCases "source_start" params threadCs tName nonEmptyTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress resolvedHash) tx) in startRed i o opNonEmpty)
    <> cancelCases startParams tName (some bNorm)
  where
    params = startParams threadCs
    tName = BS.pack srcCat4 <> bytes 28 0x02
    startRed i o op = Constr 1 [Constr 0 [I i, I o, op]]

    inps = baseBody.bInputs
    tfNorm = mkTxFixture baseBody
    tfEmpty = mkTxFixture baseBody {bInputs = []}

    bNorm = boundV1D (acceptedSubject tfNorm.tfTxId) tfNorm.tfCompactNormal False rootA
    bEmpty = boundV1D (acceptedSubject tfEmpty.tfTxId) tfEmpty.tfCompactNormal False rootA
    bForced = boundV1D (forcedSubject tfNorm.tfTxId "\x00" Nothing) tfNorm.tfCompactForced False rootA

    opNonEmpty = bodyOpening tfNorm.tfCompactNormal (inlineC (tfNorm.tfFields !! 0))
    opEmpty = bodyOpening tfEmpty.tfCompactNormal (inlineC (tfEmpty.tfFields !! 0))
    opForcedRaw = bodyOpening tfNorm.tfCompactForced (rawC 0)

    idxEmpty = sourceIndexD emptyRoot 0
    wNorm = walkDigest (walkCpAt tfNorm.tfTxId 0 inps 0)
    wEmpty = walkDigest (walkCpAt tfEmpty.tfTxId 0 [] 0)

    outNorm = scanStateD (cursorD bNorm 0 1 wNorm) idxEmpty False
    outEmpty = scanStateD (cursorD bEmpty 0 1 wEmpty) idxEmpty True
    outForced = scanStateD (cursorD bForced 0 1 wNorm) idxEmpty False

    nonEmptyTx = stepTx tName [] bNorm resolvedHash outNorm
    emptyCaseTx = stepTx tName [] bEmpty resolvedHash outEmpty
    forcedRawTx = stepTx tName [rawIn 0 (B (tfNorm.tfFields !! 0))] bForced resolvedHash outForced
    wrongNextTx = stepTx tName [] bNorm otherHash outNorm
    badCompTx = stepTx tName [] bNorm resolvedHash (scanStateD (cursorD bNorm 0 1 wNorm) idxEmpty True)
    badIdxTx = stepTx tName [] bNorm resolvedHash (scanStateD (cursorD bNorm 0 1 wNorm) (sourceIndexD emptyRoot 1) False)

-- =============================================================================
-- 3. source_resolved.main
-- =============================================================================

resolvedParams :: CurrencySymbol -> [Data]
resolvedParams thread = [B authHash, B inputFinishHash, B (symbolBytes thread), B fpPolicy]

sourceResolvedCases :: [Case]
sourceResolvedCases =
  [ -- ResolveScan (arm 0)
    spend params "ResolveScan: field 0 single-batch (2 inputs) -> authenticate (complete=True)" Accept scan0AllTx (scanRed 0 0 opF0 cp0_0 8)
  , spend params "ResolveScan: field 0 batch 1 (budget=1) -> authenticate (complete=False)" Accept scan0Part1Tx (scanRed 0 0 opF0 cp0_0 1)
  , spend params "ResolveScan: field 0 batch 2 (budget=1, first_item_index=1) -> complete=True" Accept scan0Part2Tx (scanRed 0 0 opF0 cp0_1 1)
  , spend params "ResolveScan: field 1 (reference inputs) -> authenticate" Accept scan1Tx (scanRed 0 0 opF1 cp1_0 8)
  , spend params "ResolveScan: input complete=True refused" Reject scanAlreadyCompTx (scanRed 0 0 opF0 cp0_0 1)
  , spend params "ResolveScan: budget=0 refused" Reject scan0Part1Tx (scanRed 0 0 opF0 cp0_0 0)
  , spend params "ResolveScan: exhausted checkpoint (!is_empty out_refs) refused" Reject scanExhaustedTx (scanRed 0 0 opF0 cp0_2 1)
  , spend params "ResolveScan: field_index=6 refused" Reject scanField6Tx (scanRed 0 0 opF0 cp0_0 1)
  , spend params "ResolveScan: field_index=2 refused" Reject scanField2Tx (scanRed 0 0 opF0 cp0_0 1)
  , spend params "ResolveScan: Certifying phase refused" Reject scanCertPhaseTx (scanRed 0 0 opF0 cp0_0 1)
  , spend params "ResolveScan: wrong authenticate_script_hash refused" Reject scanWrongNextTx (scanRed 0 0 opF0 cp0_0 8)
  , spend params "ResolveScan: tampered resume_script_hash refused" Reject scanBadResumeTx (scanRed 0 0 opF0 cp0_0 8)
  , spend params "ResolveScan: tampered first_item_index refused" Reject scanBadFirstIdxTx (scanRed 0 0 opF0 cp0_1 1)
  , spend params "ResolveScan: tampered out_refs order refused" Reject scanBadRefsTx (scanRed 0 0 opF0 cp0_0 8)
  , -- Advance (arm 1)
    spend params "Advance: complete=True -> input_finish_script_hash" Accept advValidTx (advRed 0 0)
  , spend params "Advance: complete=False refused" Reject advIncompleteTx (advRed 0 0)
  , spend params "Advance: wrong input_finish_script_hash refused" Reject advWrongNextTx (advRed 0 0)
  , spend params "Advance: tampered resume_script_hash refused" Reject advBadResumeTx (advRed 0 0)
  , spend params "invalid ResolveAction tag 2 refused" Reject advValidTx (Constr 1 [Constr 2 [I 0, I 0]])
  , -- ShapeOnly
    spend params "ShapeOnly: ResolveScan extra trailing field" (ShapeOnly "only input_index, output_index, opening, checkpoint and budget are read; trailing field is unread") scan0AllTx (Constr 1 [Constr 0 [I 0, I 0, opF0, B cp0_0, I 8, I 9]])
  , spend params "ShapeOnly: Advance extra trailing field" (ShapeOnly "only input_index and output_index of Advance are read; trailing field is unread") advValidTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
  ]
    <> continueCases "Advance" params threadCs tName advValidTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress inputFinishHash) tx) in advRed i o)
    <> cancelCases resolvedParams tName (some st0Done)
  where
    params = resolvedParams threadCs
    tName = BS.pack srcCat4 <> bytes 28 0x03
    scanRed i o op cp bgt = Constr 1 [Constr 0 [I i, I o, op, B cp, I bgt]]
    advRed i o = Constr 1 [Constr 1 [I i, I o]]
    idxEmpty = sourceIndexD emptyRoot 0

    inpA = inputItem txIdA 0
    inpB = inputItem txIdB 1
    refA = inputItem rootA 2
    tf = mkTxFixture baseBody {bInputs = [inpA, inpB], bRefInputs = [refA]}
    b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False rootA

    opF0 = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 0))
    opF1 = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 1))

    cp0_0 = walkCpAt tf.tfTxId 0 [inpA, inpB] 0
    cp0_1 = walkCpAt tf.tfTxId 0 [inpA, inpB] 1
    cp0_2 = walkCpAt tf.tfTxId 0 [inpA, inpB] 2
    cp1_0 = walkCpAt tf.tfTxId 1 [refA] 0
    cp1_1 = walkCpAt tf.tfTxId 1 [refA] 1

    st0_0 = scanStateD (cursorD b 0 1 (walkDigest cp0_0)) idxEmpty False
    st0_1 = scanStateD (cursorD b 0 1 (walkDigest cp0_1)) idxEmpty False
    st0Done = scanStateD (cursorD b 0 1 (walkDigest cp0_2)) idxEmpty True
    st1_0 = scanStateD (cursorD b 1 1 (walkDigest cp1_0)) idxEmpty False
    st1Done = scanStateD (cursorD b 1 1 (walkDigest cp1_1)) idxEmpty True

    outAll = resolvedStateD ownScript (resolvedInputsD st0Done 0 [inpA, inpB])
    outPart1 = resolvedStateD ownScript (resolvedInputsD st0_1 0 [inpA])
    outPart2 = resolvedStateD ownScript (resolvedInputsD st0Done 1 [inpB])
    outF1 = resolvedStateD ownScript (resolvedInputsD st1Done 0 [refA])

    scan0AllTx = stepTx tName [] st0_0 authHash outAll
    scan0Part1Tx = stepTx tName [] st0_0 authHash outPart1
    scan0Part2Tx = stepTx tName [] st0_1 authHash outPart2
    scan1Tx = stepTx tName [] st1_0 authHash outF1
    scanAlreadyCompTx = stepTx tName [] (scanStateD (cursorD b 0 1 (walkDigest cp0_0)) idxEmpty True) authHash outPart1
    scanExhaustedTx = stepTx tName [] (scanStateD (cursorD b 0 1 (walkDigest cp0_2)) idxEmpty False) authHash (resolvedStateD ownScript (resolvedInputsD st0Done 2 []))
    scanField6Tx = stepTx tName [] (scanStateD (cursorD b 6 1 (walkDigest cp0_0)) idxEmpty False) authHash outPart1
    scanField2Tx = stepTx tName [] (scanStateD (cursorD b 2 1 (walkDigest cp0_0)) idxEmpty False) authHash outPart1
    scanCertPhaseTx = stepTx tName [] (scanStateD (cursorD b 0 0 (walkDigest cp0_0)) idxEmpty False) authHash outPart1
    scanWrongNextTx = stepTx tName [] st0_0 otherHash outAll
    scanBadResumeTx = stepTx tName [] st0_0 authHash (resolvedStateD otherHash (resolvedInputsD st0Done 0 [inpA, inpB]))
    scanBadFirstIdxTx = stepTx tName [] st0_1 authHash (resolvedStateD ownScript (resolvedInputsD st0Done 0 [inpB]))
    scanBadRefsTx = stepTx tName [] st0_0 authHash (resolvedStateD ownScript (resolvedInputsD st0Done 0 [inpB, inpA]))

    advValidTx = stepTx tName [] st0Done inputFinishHash (resumeStateD ownScript st0Done)
    advIncompleteTx = stepTx tName [] st0_1 inputFinishHash (resumeStateD ownScript st0_1)
    advWrongNextTx = stepTx tName [] st0Done otherHash (resumeStateD ownScript st0Done)
    advBadResumeTx = stepTx tName [] st0Done inputFinishHash (resumeStateD otherHash st0Done)

-- =============================================================================
-- 4. source_authenticate.main
-- =============================================================================

authParams :: CurrencySymbol -> [Data]
authParams thread = [B mapHash, B (symbolBytes thread)]

sourceAuthCases :: [Case]
sourceAuthCases =
  [ spend params "valid: native ref script (lang 0, field 0) -> Some(SourceV1)" Accept lang0Tx (authRed 0 0 [witnessArgD desc0 (List [])])
  , spend params "valid: PlutusV3 ref script (lang 3, field 0) -> Some(SourceV1)" Accept lang3Tx (authRed 0 0 [witnessArgD desc3 (List [])])
  , spend params "valid: MidgardV1 ref script (lang 128, field 1) -> Some(SourceV1)" Accept lang128F1Tx (authRed 0 0 [witnessArgD desc128 (List [])])
  , spend params "valid: no reference script (lang -1) -> None" Accept noRefTx (authRed 0 0 [witnessArgD descNone (List [])])
  , spend params "valid: 2-item batch [Some(lang 0), None] with 2-leaf MPF proofs" Accept batch2Tx (authRed 0 0 [witnessArgD desc0 p1, witnessArgD descNoneB p2])
  , spend params "wrong event_pre_root refused" Reject wrongRootTx (authRed 0 0 [witnessArgD desc0 (List [])])
  , spend params "substituted descriptor (lang 3 for lang 0 root) refused" Reject lang0Tx (authRed 0 0 [witnessArgD desc3 (List [])])
  , spend params "descriptor.output_index /= input.output_index refused" Reject badOutIdxTx (authRed 0 0 [witnessArgD descOut8 (List [])])
  , spend params "non-minimal CBOR descriptor (committed in MPF) refused" Reject nonMinDescTx (authRed 0 0 [witnessArgD nonMinimalDescriptor7 (List [])])
  , spend params "trailing byte on descriptor (committed in MPF) refused" Reject trailingDescTx (authRed 0 0 [witnessArgD (desc0 <> "\x00") (List [])])
  , spend params "invalid field_index=2 refused" Reject badField2Tx (authRed 0 0 [witnessArgD desc0 (List [])])
  , spend params "empty out_refs refused" Reject emptyRefsTx (authRed 0 0 [])
  , spend params "negative first_item_index refused" Reject negFirstTx (authRed 0 0 [witnessArgD desc0 (List [])])
  , spend params "witness count mismatch (too few) refused" Reject batch2Tx (authRed 0 0 [witnessArgD desc0 p1])
  , spend params "witness count mismatch (too many) refused" Reject lang0Tx (authRed 0 0 [witnessArgD desc0 (List []), witnessArgD desc0 (List [])])
  , spend params "wrong map_script_hash refused" Reject wrongMapTx (authRed 0 0 [witnessArgD desc0 (List [])])
  , spend params "tampered resume_script_hash refused" Reject badResumeTx (authRed 0 0 [witnessArgD desc0 (List [])])
  , spend params "ShapeOnly: AuthenticateArgs extra trailing field" (ShapeOnly "only input_index, output_index and witnesses are read; trailing field is unread") lang0Tx (Constr 1 [Constr 0 [I 0, I 0, List [witnessArgD desc0 (List [])], I 9]])
  , spend params "ShapeOnly: AuthenticateArgs wrong constructor tag" (ShapeOnly "one-constructor AuthenticateArgs record has no arm to select; all three fields are checked as before") lang0Tx (Constr 1 [Constr 1 [I 0, I 0, List [witnessArgD desc0 (List [])]]])
  ]
    <> continueCases "source_authenticate" params threadCs tName lang0Tx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress mapHash) tx) in authRed i o [witnessArgD desc0 (List [])])
    <> cancelCases authParams tName (some (inStOf 0 (singleLeafRoot outRef7 desc0) 2 [outRef7]))
  where
    params = authParams threadCs
    tName = BS.pack srcCat4 <> bytes 28 0x04
    authRed i o ws = Constr 1 [Constr 0 [I i, I o, List ws]]
    idxEmpty = sourceIndexD emptyRoot 0

    outRef7 = inputItem rootA 7
    outRef8 = inputItem txIdA 8
    desc0 = outputDescriptorCbor 7 0
    desc3 = outputDescriptorCbor 7 3
    desc128 = outputDescriptorCbor 7 128
    descNone = outputDescriptorCbor 7 (-1)
    descOut8 = outputDescriptorCbor 8 0
    descNoneB = outputDescriptorCbor 8 (-1)

    (root2, p1, p2) = twoLeafMpf (outRef7, desc0) (outRef8, descNoneB)

    advOf fi preRoot =
      let b = boundV1D (acceptedSubject rootA) "" False preRoot
       in scanStateD (cursorD b fi 1 rootA) idxEmpty True
    inStOf fi preRoot firstIdx refs = resolvedStateD resolvedHash (resolvedInputsD (advOf fi preRoot) firstIdx refs)
    outStOf fi preRoot cands = pendingStateD resolvedHash (pendingV1D (advOf fi preRoot) cands)

    srcFor fi itemIdx ref lang = sourceD fi itemIdx ref lang hashA 4 rootA

    lang0Tx = stepTx tName [] (inStOf 0 (singleLeafRoot outRef7 desc0) 2 [outRef7]) mapHash (outStOf 0 (singleLeafRoot outRef7 desc0) [some (srcFor 0 2 outRef7 0)])
    lang3Tx = stepTx tName [] (inStOf 0 (singleLeafRoot outRef7 desc3) 2 [outRef7]) mapHash (outStOf 0 (singleLeafRoot outRef7 desc3) [some (srcFor 0 2 outRef7 3)])
    lang128F1Tx = stepTx tName [] (inStOf 1 (singleLeafRoot outRef7 desc128) 3 [outRef7]) mapHash (outStOf 1 (singleLeafRoot outRef7 desc128) [some (srcFor 1 3 outRef7 128)])
    noRefTx = stepTx tName [] (inStOf 0 (singleLeafRoot outRef7 descNone) 0 [outRef7]) mapHash (outStOf 0 (singleLeafRoot outRef7 descNone) [none])
    batch2Tx = stepTx tName [] (inStOf 0 root2 0 [outRef7, outRef8]) mapHash (outStOf 0 root2 [some (srcFor 0 0 outRef7 0), none])

    wrongRootTx = stepTx tName [] (inStOf 0 rootA 0 [outRef7]) mapHash (outStOf 0 rootA [some (srcFor 0 0 outRef7 0)])
    badOutIdxTx = stepTx tName [] (inStOf 0 (singleLeafRoot outRef7 descOut8) 0 [outRef7]) mapHash (outStOf 0 (singleLeafRoot outRef7 descOut8) [some (srcFor 0 0 outRef7 0)])
    nonMinDescTx = stepTx tName [] (inStOf 0 (singleLeafRoot outRef7 nonMinimalDescriptor7) 2 [outRef7]) mapHash (outStOf 0 (singleLeafRoot outRef7 nonMinimalDescriptor7) [some (srcFor 0 2 outRef7 0)])
    trailingDescTx = stepTx tName [] (inStOf 0 (singleLeafRoot outRef7 (desc0 <> "\x00")) 2 [outRef7]) mapHash (outStOf 0 (singleLeafRoot outRef7 (desc0 <> "\x00")) [some (srcFor 0 2 outRef7 0)])
    badField2Tx = stepTx tName [] (inStOf 2 (singleLeafRoot outRef7 desc0) 0 [outRef7]) mapHash (outStOf 2 (singleLeafRoot outRef7 desc0) [some (srcFor 2 0 outRef7 0)])
    emptyRefsTx = stepTx tName [] (inStOf 0 (singleLeafRoot outRef7 desc0) 0 []) mapHash (outStOf 0 (singleLeafRoot outRef7 desc0) [])
    negFirstTx = stepTx tName [] (inStOf 0 (singleLeafRoot outRef7 desc0) (-1) [outRef7]) mapHash (outStOf 0 (singleLeafRoot outRef7 desc0) [some (srcFor 0 (-1) outRef7 0)])
    wrongMapTx = stepTx tName [] (inStOf 0 (singleLeafRoot outRef7 desc0) 2 [outRef7]) otherHash (outStOf 0 (singleLeafRoot outRef7 desc0) [some (srcFor 0 2 outRef7 0)])
    badResumeTx = stepTx tName [] (inStOf 0 (singleLeafRoot outRef7 desc0) 2 [outRef7]) mapHash (pendingStateD otherHash (pendingV1D (advOf 0 (singleLeafRoot outRef7 desc0)) [some (srcFor 0 2 outRef7 0)]))

-- =============================================================================
-- 5. source_map.main
-- =============================================================================

mapParams :: CurrencySymbol -> [Data]
mapParams thread = [B (symbolBytes thread)]

sourceMapCases :: [Case]
sourceMapCases =
  [ spend params "valid: First insert on empty trie (count 0 -> 1)" Accept firstTx (mapRed 0 0 [some (firstAdmD (List []))])
  , spend params "valid: None candidate + None admission leaves index unchanged" Accept noneAdmTx (mapRed 0 0 [none])
  , spend params "valid: priority ref (field 1) replaces inline witness (field 6)" Accept refReplacesWitTx (mapRed 0 0 [some (existingAdmD srcWit0 (List []))])
  , spend params "valid: priority spend (field 0) replaces inline witness (field 6)" Accept spendReplacesWitTx (mapRed 0 0 [some (existingAdmD srcWit0 (List []))])
  , spend params "valid: priority inline witness (field 6) keeps spend (field 0)" Accept witKeepsSpendTx (mapRed 0 0 [some (existingAdmD srcSpend2_3 (List []))])
  , spend params "valid: priority later witness (item 9) keeps earlier witness (item 1)" Accept witKeepsEarlierTx (mapRed 0 0 [some (existingAdmD srcWit1 (List []))])
  , spend params "valid: priority earlier witness (item 1) replaces later witness (item 9)" Accept witReplacesLaterTx (mapRed 0 0 [some (existingAdmD srcWit9 (List []))])
  , spend params "valid: priority lower outref (field 1) replaces higher outref (field 0)" Accept lowRefReplacesSpendTx (mapRed 0 0 [some (existingAdmD srcSpendOut9 (List []))])
  , spend params "valid: priority lower outref (field 0) replaces higher outref (field 1)" Accept lowSpendReplacesRefTx (mapRed 0 0 [some (existingAdmD srcRefOut9 (List []))])
  , spend params "valid: priority higher outref (field 1) keeps lower outref (field 0)" Accept highRefKeepsSpendTx (mapRed 0 0 [some (existingAdmD srcSpendOut3 (List []))])
  , spend params "valid: multi-item batch [None, First, Existing(replace)] + golden off-chain root" Accept goldenBatchTx (mapRed 0 0 [none, some (firstAdmD (List [])), some (existingAdmD vecSpent (List [])), some (existingAdmD vecRef (List [])), some (existingAdmD vecRef (List []))])
  , spend params "valid: 64-branch max MPF First insert preserves exact root" Accept maxBranchTx (mapRed 0 0 [some (firstAdmD maxBranchesProof)])
  , spend params "valid: 64-fork max MPF First insert preserves exact root" Accept maxForkTx (mapRed 0 0 [some (firstAdmD maxForksProof)])
  , spend params "wrong resume_script_hash destination refused" Reject wrongResumeTx (mapRed 0 0 [none])
  , spend params "fresh None thread datum refused" Reject (noneAdmTx {inputs = [threadIn tName (stepDatum none)]}) (mapRed 0 0 [none])
  , spend params "empty candidates refused" Reject emptyCandTx (mapRed 0 0 [])
  , spend params "admissions length mismatch (too short) refused" Reject firstTx (mapRed 0 0 [])
  , spend params "admissions length mismatch (too long) refused" Reject noneAdmTx (mapRed 0 0 [none, none])
  , spend params "None candidate with Some admission refused" Reject noneAdmTx (mapRed 0 0 [some (firstAdmD (List []))])
  , spend params "None candidate with malformed None (Constr 1 [I 9]) refused" Reject noneAdmTx (mapRed 0 0 [Constr 1 [I 9]])
  , spend params "Some candidate with None admission refused" Reject firstTx (mapRed 0 0 [none])
  , spend params "First on already-present key refused" Reject dupFirstTx (mapRed 0 0 [some (firstAdmD (List []))])
  , spend params "Existing with substituted previous value refused" Reject subPrevTx (mapRed 0 0 [some (existingAdmD srcRefBadLang (List []))])
  , spend params "candidate with 27-byte script_hash refused" Reject shortHashCandTx (mapRed 0 0 [some (firstAdmD (List []))])
  , spend params "candidate with negative item_index refused" Reject negItemCandTx (mapRed 0 0 [some (firstAdmD (List []))])
  , spend params "candidate with invalid field_index=2 refused" Reject badFieldCandTx (mapRed 0 0 [some (firstAdmD (List []))])
  , spend params "ShapeOnly: MapArgs extra trailing field" (ShapeOnly "only input_index, output_index and admissions are read; trailing field is unread") firstTx (Constr 1 [Constr 0 [I 0, I 0, List [some (firstAdmD (List []))], I 9]])
  , spend params "ShapeOnly: MapArgs wrong constructor tag" (ShapeOnly "one-constructor MapArgs record has no arm to select; all three fields are checked as before") firstTx (Constr 1 [Constr 1 [I 0, I 0, List [some (firstAdmD (List []))]]])
  ]
    <> continueCases "source_map" params threadCs tName firstTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress resolvedHash) tx) in mapRed i o [some (firstAdmD (List []))])
    <> cancelCases mapParams tName (some (pendOf idxEmpty [some srcWit4]))
  where
    params = mapParams threadCs
    tName = BS.pack srcCat4 <> bytes 28 0x05
    mapRed i o adms = Constr 1 [Constr 0 [I i, I o, List adms]]

    b = boundV1D (acceptedSubject rootA) "" False rootA
    cur = cursorD b 6 1 rootA
    idxEmpty = sourceIndexD emptyRoot 0
    idxSingle s = sourceIndexD (singleLeafRoot hashA (serialise s)) 1

    mkSrc fi ii out =
      sourceD fi ii (if fi == 6 then serialise (I ii) else inputItem txIdA out) 0 hashA 4 commA

    srcWit0 = mkSrc 6 0 0
    srcWit1 = mkSrc 6 1 0
    srcWit4 = mkSrc 6 4 0
    srcWit9 = mkSrc 6 9 0
    srcRef8_2 = mkSrc 1 8 2
    srcSpend2_3 = mkSrc 0 2 3
    srcSpendOut9 = mkSrc 0 2 9
    srcRefOut9 = mkSrc 1 0 9
    srcSpendOut3 = mkSrc 0 0 3
    srcRefBadLang = sourceD 1 2 (inputItem txIdA 0) 3 hashA 4 commA

    -- Differential golden vector from source-index.test.ak:132-175
    vecSpent = sourceD 0 0 (inputItem txIdB 3) 0 hashA 4 commA
    vecRef = sourceD 1 0 (inputItem txIdA 9) 0 hashA 4 commA
    vecWit0 = sourceD 6 0 "\x00" 0 hashA 4 commA
    vecWit1 = sourceD 6 1 "\x01" 0 hashA 4 commA
    goldenRoot = hex "55f9bdabe4400653437d3a254a210a6823b120de719d2b96ca0f36c030af1661"

    -- Maximum 64-branch / 64-fork vectors from source-index.test.ak:202-253
    maxBranchesProof = List (replicate 64 (Constr 0 [I 0, B (bs 128 17)]))
    maxBranchesPre = sourceIndexD (hex "448dff39dac4ee03d1da890df9de74c4b53d5497270f123787204a81a58529ff") 129
    maxBranchesPost = sourceIndexD (hex "7a87b94cec6d17f0a9fe103de0250f97f10748c60d76c33f421b25a7c358a0db") 130

    hashAPath = blake hashA
    maxForksProof =
      List $
        [ Constr 1 [I 0, Constr 0 [I ((toInteger (nibbleAt hashAPath i) + 1) `mod` 16), B (bs (62 - i) 15), B (bs 32 17)]]
        | i <- [0 .. 62]
        ]
          <> [Constr 0 [I 0, B (bs 128 17)]]
    maxForksPre = sourceIndexD (hex "88bc5bc95f4487e1d5bc5fc6ca9edebece573c37a580c81bf0b4470d7b49b5a2") 129
    maxForksPost = sourceIndexD (hex "567b6bad44c6b21e687c5043d7635fcbd2814a4cff577b34b961b764f9a9e0a3") 130

    advOf idx = scanStateD cur idx False
    pendOf idx cands = pendingStateD resolvedHash (pendingV1D (advOf idx) cands)
    mkMapTx idxIn cands idxOut = stepTx tName [] (pendOf idxIn cands) resolvedHash (advOf idxOut)

    firstTx = mkMapTx idxEmpty [some srcWit4] (idxSingle srcWit4)
    noneAdmTx = mkMapTx idxEmpty [none] idxEmpty
    refReplacesWitTx = mkMapTx (idxSingle srcWit0) [some srcRef8_2] (idxSingle srcRef8_2)
    spendReplacesWitTx = mkMapTx (idxSingle srcWit0) [some srcSpend2_3] (idxSingle srcSpend2_3)
    witKeepsSpendTx = mkMapTx (idxSingle srcSpend2_3) [some srcWit0] (idxSingle srcSpend2_3)
    witKeepsEarlierTx = mkMapTx (idxSingle srcWit1) [some srcWit9] (idxSingle srcWit1)
    witReplacesLaterTx = mkMapTx (idxSingle srcWit9) [some srcWit1] (idxSingle srcWit1)
    lowRefReplacesSpendTx = mkMapTx (idxSingle srcSpendOut9) [some srcRef8_2] (idxSingle srcRef8_2)
    lowSpendReplacesRefTx = mkMapTx (idxSingle srcRefOut9) [some srcSpendOut3] (idxSingle srcSpendOut3)
    highRefKeepsSpendTx = mkMapTx (idxSingle srcSpendOut3) [some srcRefOut9] (idxSingle srcSpendOut3)
    goldenBatchTx = mkMapTx idxEmpty [none, some vecSpent, some vecRef, some vecWit0, some vecWit1] (sourceIndexD goldenRoot 1)
    maxBranchTx = mkMapTx maxBranchesPre [some srcWit4] maxBranchesPost
    maxForkTx = mkMapTx maxForksPre [some srcWit4] maxForksPost

    wrongResumeTx = stepTx tName [] (pendOf idxEmpty [none]) otherHash (advOf idxEmpty)
    emptyCandTx = mkMapTx idxEmpty [] idxEmpty
    dupFirstTx = mkMapTx (idxSingle srcWit0) [some srcRef8_2] (sourceIndexD (singleLeafRoot hashA (serialise srcRef8_2)) 2)
    subPrevTx = mkMapTx (idxSingle (mkSrc 1 2 0)) [some srcWit0] (idxSingle (mkSrc 1 2 0))
    shortHashCandTx = mkMapTx idxEmpty [some (sourceD 6 0 "\x00" 0 (bytes 27 0x22) 4 commA)] idxEmpty
    negItemCandTx = mkMapTx idxEmpty [some (sourceD 6 (-1) "\x00" 0 hashA 4 commA)] idxEmpty
    badFieldCandTx = mkMapTx idxEmpty [some (sourceD 2 0 "\x00" 0 hashA 4 commA)] idxEmpty

-- =============================================================================
-- 6. source_input_finish.main
-- =============================================================================

inputFinishParams :: CurrencySymbol -> [Data]
inputFinishParams thread = [B witnessGrammarHash, B (symbolBytes thread), B fpPolicy]

sourceInputFinishCases :: [Case]
sourceInputFinishCases =
  [ spend params "valid: field 0 exhausted -> field 1 non-empty (resumeHash, complete=False)" Accept f0ToF1Tx (ifRed 0 0 opF0 cp0Done opF1)
  , spend params "valid: field 0 empty -> field 1 empty (resumeHash, complete=True)" Accept f0EmptyToF1EmptyTx (ifRed 0 0 opEmptyF0 cpEmpty0 opEmptyF1)
  , spend params "valid: field 1 exhausted -> field 6 (witnessGrammarHash, Certifying, complete=False)" Accept f1ToF6Tx (ifRed 0 0 opF1 cp1Done opF6)
  , spend params "unexhausted field 0 (complete=False) refused" Reject f0UnexFalseTx (ifRed 0 0 opF0 cp0Start opF1)
  , spend params "unexhausted field 0 with forged complete=True refused" Reject f0UnexForgedTx (ifRed 0 0 opF0 cp0Start opF1)
  , spend params "unexhausted field 1 with forged complete=True refused" Reject f1UnexForgedTx (ifRed 0 0 opF1 cp1Start opF6)
  , spend params "field_index=6 refused" Reject badField6Tx (ifRed 0 0 opF1 cp1Done opF6)
  , spend params "field 0 -> 1 routed to witnessGrammarHash refused" Reject f0WrongTargetTx (ifRed 0 0 opF0 cp0Done opF1)
  , spend params "field 1 -> 6 routed to resume_script_hash refused" Reject f1WrongTargetTx (ifRed 0 0 opF1 cp1Done opF6)
  , spend params "field 1 -> 6 with body opening for next_opening refused" Reject f1ToF6Tx (ifRed 0 0 opF1 cp1Done opF1)
  , spend params "ShapeOnly: InputFinishArgs extra trailing field" (ShapeOnly "only input_index, output_index, opening, checkpoint and next_opening are read; trailing field is unread") f1ToF6Tx (Constr 1 [Constr 0 [I 0, I 0, opF1, B cp1Done, opF6, I 9]])
  , spend params "ShapeOnly: InputFinishArgs wrong constructor tag" (ShapeOnly "one-constructor InputFinishArgs record has no arm to select; all five fields are checked as before") f1ToF6Tx (Constr 1 [Constr 1 [I 0, I 0, opF1, B cp1Done, opF6]])
  ]
    <> continueCases "source_input_finish" params threadCs tName f1ToF6Tx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress witnessGrammarHash) tx) in ifRed i o opF1 cp1Done opF6)
    <> cancelCases inputFinishParams tName (some (resumeStateD resolvedHash st1Done))
  where
    params = inputFinishParams threadCs
    tName = BS.pack srcCat4 <> bytes 28 0x06
    ifRed i o op cp nextOp = Constr 1 [Constr 0 [I i, I o, op, B cp, nextOp]]
    idxEmpty = sourceIndexD emptyRoot 0

    inps = [inputItem txIdA 0]
    refs = [inputItem txIdB 1]
    wits = [versionedScriptCbor 0 "\xaa\xbb"]
    tf = mkTxFixture baseBody {bInputs = inps, bRefInputs = refs, bScriptWits = wits}
    tfEmpty = mkTxFixture baseBody {bInputs = [], bRefInputs = [], bScriptWits = []}

    b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False rootA
    bEmpty = boundV1D (acceptedSubject tfEmpty.tfTxId) tfEmpty.tfCompactNormal False rootA

    opF0 = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 0))
    opF1 = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 1))
    opF6 = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (inlineC (tf.tfFields !! 6))
    opEmptyF0 = bodyOpening tfEmpty.tfCompactNormal (inlineC (tfEmpty.tfFields !! 0))
    opEmptyF1 = bodyOpening tfEmpty.tfCompactNormal (inlineC (tfEmpty.tfFields !! 1))

    cp0Start = walkCpAt tf.tfTxId 0 inps 0
    cp0Done = walkCpAt tf.tfTxId 0 inps 1
    cp1Start = walkCpAt tf.tfTxId 1 refs 0
    cp1Done = walkCpAt tf.tfTxId 1 refs 1
    cpEmpty0 = walkCpAt tfEmpty.tfTxId 0 [] 0
    cpEmpty1 = walkCpAt tfEmpty.tfTxId 1 [] 0
    cp6Init = grammarCpAt tf.tfTxId 6 wits 0

    st0Done = scanStateD (cursorD b 0 1 (walkDigest cp0Done)) idxEmpty True
    st1Start = scanStateD (cursorD b 1 1 (walkDigest cp1Start)) idxEmpty False
    st1Done = scanStateD (cursorD b 1 1 (walkDigest cp1Done)) idxEmpty True
    st6Cert = scanStateD (cursorD b 6 0 (grammarDigest cp6Init)) idxEmpty False
    stEmpty0 = scanStateD (cursorD bEmpty 0 1 (walkDigest cpEmpty0)) idxEmpty True
    stEmpty1 = scanStateD (cursorD bEmpty 1 1 (walkDigest cpEmpty1)) idxEmpty True

    f0ToF1Tx = stepTx tName [] (resumeStateD resolvedHash st0Done) resolvedHash st1Start
    f0EmptyToF1EmptyTx = stepTx tName [] (resumeStateD resolvedHash stEmpty0) resolvedHash stEmpty1
    f1ToF6Tx = stepTx tName [] (resumeStateD resolvedHash st1Done) witnessGrammarHash st6Cert
    f0UnexFalseTx = stepTx tName [] (resumeStateD resolvedHash (scanStateD (cursorD b 0 1 (walkDigest cp0Start)) idxEmpty False)) resolvedHash st1Start
    f0UnexForgedTx = stepTx tName [] (resumeStateD resolvedHash (scanStateD (cursorD b 0 1 (walkDigest cp0Start)) idxEmpty True)) resolvedHash st1Start
    f1UnexForgedTx = stepTx tName [] (resumeStateD resolvedHash (scanStateD (cursorD b 1 1 (walkDigest cp1Start)) idxEmpty True)) witnessGrammarHash st6Cert
    badField6Tx = stepTx tName [] (resumeStateD resolvedHash (scanStateD (cursorD b 6 1 (walkDigest cp1Done)) idxEmpty True)) witnessGrammarHash st6Cert
    f0WrongTargetTx = stepTx tName [] (resumeStateD resolvedHash st0Done) witnessGrammarHash st1Start
    f1WrongTargetTx = stepTx tName [] (resumeStateD resolvedHash st1Done) resolvedHash st6Cert

-- =============================================================================
-- 7. source_grammar.main
-- =============================================================================

grammarParams :: CurrencySymbol -> [Data]
grammarParams thread = [B witnessScanHash, B (symbolBytes thread), B fpPolicy]

sourceGrammarCases :: [Case]
sourceGrammarCases =
  [ spend params "complete single-batch (2 witnesses, budget=32 > 16) -> witness_scan (complete=False)" Accept compTwoTx (gramRed 0 0 opTwo cpTwo0 32)
  , spend params "complete single-batch (empty field 6) -> witness_scan (complete=True)" Accept compEmptyTx (gramRed 0 0 opEmpty cpEmpty0 1)
  , spend params "partial batch (budget=1 on 2 witnesses) -> loops to ownScript (Certifying)" Accept part1Tx (gramRed 0 0 opTwo cpTwo0 1)
  , spend params "second batch (budget=1 on last witness) -> witness_scan (Walking)" Accept part2Tx (gramRed 0 0 opTwo cpTwo1 1)
  , spend params "complete single-batch with tier-3 chunked carriage -> witness_scan" Accept compChunkTx (gramRed 0 0 opChunk cpChunk0 16)
  , spend params "complete batch routed to ownScript refused" Reject compWrongOwnTx (gramRed 0 0 opTwo cpTwo0 16)
  , spend params "partial batch routed to witness_scan refused" Reject partWrongNextTx (gramRed 0 0 opTwo cpTwo0 1)
  , spend params "input with complete=True refused" Reject alreadyCompTx (gramRed 0 0 opTwo cpTwo0 16)
  , spend params "budget = 0 refused" Reject part1Tx (gramRed 0 0 opTwo cpTwo0 0)
  , spend params "cursor with field_index /= 6 refused" Reject badField8Tx (gramRed 0 0 opTwo cpTwo0 16)
  , spend params "cursor in Walking phase refused" Reject badPhaseTx (gramRed 0 0 opTwo cpTwo0 16)
  , spend params "ShapeOnly: GrammarArgs extra trailing field" (ShapeOnly "only input_index, output_index, opening, checkpoint and budget are read; trailing field is unread") compTwoTx (Constr 1 [Constr 0 [I 0, I 0, opTwo, B cpTwo0, I 32, I 9]])
  , spend params "ShapeOnly: GrammarArgs wrong constructor tag" (ShapeOnly "one-constructor GrammarArgs record has no arm to select; all five fields are checked as before") compTwoTx (Constr 1 [Constr 1 [I 0, I 0, opTwo, B cpTwo0, I 32]])
  ]
    <> continueCases "source_grammar" params threadCs tName compTwoTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress witnessScanHash) tx) in gramRed i o opTwo cpTwo0 32)
    <> cancelCases grammarParams tName (some stTwo0)
  where
    params = grammarParams threadCs
    tName = BS.pack srcCat4 <> bytes 28 0x07
    gramRed i o op cp bgt = Constr 1 [Constr 0 [I i, I o, op, B cp, I bgt]]
    idxEmpty = sourceIndexD emptyRoot 0

    wits2 = [versionedScriptCbor 0 "\xaa\xbb", versionedScriptCbor 3 "\xcc\xdd"]
    witsChunk = [chunkedWitnessScript, versionedScriptCbor 128 "\x01\x02"]
    tfTwo = mkTxFixture baseBody {bScriptWits = wits2}
    tfEmpty = mkTxFixture baseBody {bScriptWits = []}
    tfChunk = mkTxFixture baseBody {bScriptWits = witsChunk}

    bTwo = boundV1D (acceptedSubject tfTwo.tfTxId) tfTwo.tfCompactNormal False rootA
    bEmpty = boundV1D (acceptedSubject tfEmpty.tfTxId) tfEmpty.tfCompactNormal False rootA
    bChunk = boundV1D (acceptedSubject tfChunk.tfTxId) tfChunk.tfCompactNormal False rootA

    opTwo = witnessOpening tfTwo.tfCompactNormal tfTwo.tfWitnessSetData (inlineC (tfTwo.tfFields !! 6))
    opEmpty = witnessOpening tfEmpty.tfCompactNormal tfEmpty.tfWitnessSetData (inlineC (tfEmpty.tfFields !! 6))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 6
    opChunk = witnessOpening tfChunk.tfCompactNormal tfChunk.tfWitnessSetData chunkCarriage

    cpTwo0 = grammarCpAt tfTwo.tfTxId 6 wits2 0
    cpTwo1 = grammarCpAt tfTwo.tfTxId 6 wits2 1
    cpEmpty0 = grammarCpAt tfEmpty.tfTxId 6 [] 0
    cpChunk0 = grammarCpAt tfChunk.tfTxId 6 witsChunk 0

    wTwo0 = walkDigest (walkCpAt tfTwo.tfTxId 6 wits2 0)
    wEmpty0 = walkDigest (walkCpAt tfEmpty.tfTxId 6 [] 0)
    wChunk0 = walkDigest (walkCpAt tfChunk.tfTxId 6 witsChunk 0)

    stTwo0 = scanStateD (cursorD bTwo 6 0 (grammarDigest cpTwo0)) idxEmpty False
    stTwo1 = scanStateD (cursorD bTwo 6 0 (grammarDigest cpTwo1)) idxEmpty False
    stTwoDone = scanStateD (cursorD bTwo 6 1 wTwo0) idxEmpty False
    stEmpty0 = scanStateD (cursorD bEmpty 6 0 (grammarDigest cpEmpty0)) idxEmpty False
    stEmptyDone = scanStateD (cursorD bEmpty 6 1 wEmpty0) idxEmpty True
    stChunk0 = scanStateD (cursorD bChunk 6 0 (grammarDigest cpChunk0)) idxEmpty False
    stChunkDone = scanStateD (cursorD bChunk 6 1 wChunk0) idxEmpty False

    compTwoTx = stepTx tName [] stTwo0 witnessScanHash stTwoDone
    compEmptyTx = stepTx tName [] stEmpty0 witnessScanHash stEmptyDone
    part1Tx = stepTx tName [] stTwo0 ownScript stTwo1
    part2Tx = stepTx tName [] stTwo1 witnessScanHash stTwoDone
    compChunkTx = stepTx tName chunkRefs stChunk0 witnessScanHash stChunkDone
    compWrongOwnTx = stepTx tName [] stTwo0 ownScript stTwoDone
    partWrongNextTx = stepTx tName [] stTwo0 witnessScanHash stTwo1
    alreadyCompTx = stepTx tName [] (scanStateD (cursorD bTwo 6 0 (grammarDigest cpTwo0)) idxEmpty True) witnessScanHash stTwoDone
    badField8Tx = stepTx tName [] (scanStateD (cursorD bTwo 8 0 (grammarDigest cpTwo0)) idxEmpty False) witnessScanHash stTwoDone
    badPhaseTx = stepTx tName [] (scanStateD (cursorD bTwo 6 1 (grammarDigest cpTwo0)) idxEmpty False) witnessScanHash stTwoDone

-- =============================================================================
-- 8. source_witnesses.main
-- =============================================================================

witnessesParams :: CurrencySymbol -> [Data]
witnessesParams thread = [B mapHash, B finishHash, B (symbolBytes thread), B fpPolicy]

sourceWitnessesCases :: [Case]
sourceWitnessesCases =
  [ -- WitnessScan (arm 0)
    spend params "WitnessScan: all 3 languages (Native, PlutusV3, MidgardV1, budget=32) -> map" Accept scanAll3Tx (wScanRed 0 0 op3 w3Cp0 32)
  , spend params "WitnessScan: multi-batch budget=1 item 0 -> map (complete=False)" Accept scanPart1Tx (wScanRed 0 0 op3 w3Cp0 1)
  , spend params "WitnessScan: multi-batch budget=2 items 1..2 -> map (complete=True)" Accept scanPart2Tx (wScanRed 0 0 op3 w3Cp1 2)
  , spend params "WitnessScan: tier-3 chunked carriage (> 15,148 B script) -> map" Accept scanChunkTx (wScanRed 0 0 opChunk wChunkCp0 16)
  , spend params "WitnessScan: already-exhausted checkpoint with complete=False emits empty candidates" Accept scanExhaustedEmptyTx (wScanRed 0 0 op3 w3Cp3 1)
  , spend params "WitnessScan: input complete=True refused" Reject scanAlreadyCompTx (wScanRed 0 0 op3 w3Cp0 1)
  , spend params "WitnessScan: budget=0 refused" Reject scanPart1Tx (wScanRed 0 0 op3 w3Cp0 0)
  , spend params "WitnessScan: field_index /= 6 refused" Reject scanBadFieldTx (wScanRed 0 0 op3 w3Cp0 1)
  , spend params "WitnessScan: Certifying phase refused" Reject scanCertPhaseTx (wScanRed 0 0 op3 w3Cp0 1)
  , spend params "WitnessScan: non-canonical language tag (18 00) refused" Reject scanNonCanonTx (wScanRed 0 0 opNonCanon wNonCanonCp0 1)
  , spend params "WitnessScan: trailing byte on script item refused" Reject scanTrailingTx (wScanRed 0 0 opTrailing wTrailingCp0 1)
  , spend params "WitnessScan: invalid language tag (2) refused" Reject scanBadLangTx (wScanRed 0 0 opBadLang wBadLangCp0 1)
  , spend params "WitnessScan: wrong map_script_hash refused" Reject scanWrongMapTx (wScanRed 0 0 op3 w3Cp0 32)
  , spend params "WitnessScan: tampered resume_script_hash refused" Reject scanBadResumeTx (wScanRed 0 0 op3 w3Cp0 32)
  , -- Finish (arm 1)
    spend params "Finish: complete=True -> finish_script_hash unchanged" Accept finValidTx (wFinRed 0 0)
  , spend params "Finish: complete=False refused" Reject finIncompleteTx (wFinRed 0 0)
  , spend params "Finish: wrong finish_script_hash refused" Reject finWrongNextTx (wFinRed 0 0)
  , spend params "invalid WitnessAction tag 2 refused" Reject finValidTx (Constr 1 [Constr 2 [I 0, I 0]])
  , -- ShapeOnly
    spend params "ShapeOnly: WitnessScan extra trailing field" (ShapeOnly "only input_index, output_index, opening, checkpoint and budget are read; trailing field is unread") scanAll3Tx (Constr 1 [Constr 0 [I 0, I 0, op3, B w3Cp0, I 32, I 9]])
  , spend params "ShapeOnly: Finish extra trailing field" (ShapeOnly "only input_index and output_index of Finish are read; trailing field is unread") finValidTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
  ]
    <> continueCases "Finish" params threadCs tName finValidTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress finishHash) tx) in wFinRed i o)
    <> cancelCases witnessesParams tName (some st3Done)
  where
    params = witnessesParams threadCs
    tName = BS.pack srcCat4 <> bytes 28 0x08
    wScanRed i o op cp bgt = Constr 1 [Constr 0 [I i, I o, op, B cp, I bgt]]
    wFinRed i o = Constr 1 [Constr 1 [I i, I o]]
    idxEmpty = sourceIndexD emptyRoot 0

    wits3 = [versionedScriptCbor 0 "\xaa\xbb", versionedScriptCbor 3 "\xcc\xdd\xee", versionedScriptCbor 128 "\x01"]
    witsChunk = [chunkedWitnessScript]
    witsNonCanon = ["\x82\x18\x00\x42\xaa\xbb"]
    witsTrailing = ["\x82\x00\x42\xaa\xbb\x00"]
    witsBadLang = ["\x82\x02\x42\xaa\xbb"]

    tf3 = mkTxFixture baseBody {bScriptWits = wits3}
    tfChunk = mkTxFixture baseBody {bScriptWits = witsChunk}
    tfNonCanon = mkTxFixture baseBody {bScriptWits = witsNonCanon}
    tfTrailing = mkTxFixture baseBody {bScriptWits = witsTrailing}
    tfBadLang = mkTxFixture baseBody {bScriptWits = witsBadLang}

    bOf tf = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False rootA
    opOf tf = witnessOpening tf.tfCompactNormal tf.tfWitnessSetData (inlineC (tf.tfFields !! 6))

    b3 = bOf tf3
    op3 = opOf tf3
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 6
    opChunk = witnessOpening tfChunk.tfCompactNormal tfChunk.tfWitnessSetData chunkCarriage
    opNonCanon = opOf tfNonCanon
    opTrailing = opOf tfTrailing
    opBadLang = opOf tfBadLang

    w3Cp0 = walkCpAt tf3.tfTxId 6 wits3 0
    w3Cp1 = walkCpAt tf3.tfTxId 6 wits3 1
    w3Cp3 = walkCpAt tf3.tfTxId 6 wits3 3
    wChunkCp0 = walkCpAt tfChunk.tfTxId 6 witsChunk 0
    wChunkCp1 = walkCpAt tfChunk.tfTxId 6 witsChunk 1
    wNonCanonCp0 = walkCpAt tfNonCanon.tfTxId 6 witsNonCanon 0
    wNonCanonCp1 = walkCpAt tfNonCanon.tfTxId 6 witsNonCanon 1
    wTrailingCp0 = walkCpAt tfTrailing.tfTxId 6 witsTrailing 0
    wBadLangCp0 = walkCpAt tfBadLang.tfTxId 6 witsBadLang 0

    st3_0 = scanStateD (cursorD b3 6 1 (walkDigest w3Cp0)) idxEmpty False
    st3_1 = scanStateD (cursorD b3 6 1 (walkDigest w3Cp1)) idxEmpty False
    st3Done = scanStateD (cursorD b3 6 1 (walkDigest w3Cp3)) idxEmpty True

    srcW0 = witnessSourceD 0 0 "\xaa\xbb"
    srcW1 = witnessSourceD 1 3 "\xcc\xdd\xee"
    srcW2 = witnessSourceD 2 128 "\x01"
    srcChunk0 = witnessSourceD 0 3 (bs 16_000 0xab)

    outAll3 = pendingStateD ownScript (pendingV1D st3Done [some srcW0, some srcW1, some srcW2])
    outPart1 = pendingStateD ownScript (pendingV1D st3_1 [some srcW0])
    outPart2 = pendingStateD ownScript (pendingV1D st3Done [some srcW1, some srcW2])

    stChunk0 = scanStateD (cursorD (bOf tfChunk) 6 1 (walkDigest wChunkCp0)) idxEmpty False
    stChunkDone = scanStateD (cursorD (bOf tfChunk) 6 1 (walkDigest wChunkCp1)) idxEmpty True
    outChunk = pendingStateD ownScript (pendingV1D stChunkDone [some srcChunk0])

    scanAll3Tx = stepTx tName [] st3_0 mapHash outAll3
    scanPart1Tx = stepTx tName [] st3_0 mapHash outPart1
    scanPart2Tx = stepTx tName [] st3_1 mapHash outPart2
    scanChunkTx = stepTx tName chunkRefs stChunk0 mapHash outChunk
    scanExhaustedEmptyTx = stepTx tName [] (scanStateD (cursorD b3 6 1 (walkDigest w3Cp3)) idxEmpty False) mapHash (pendingStateD ownScript (pendingV1D st3Done []))
    scanAlreadyCompTx = stepTx tName [] (scanStateD (cursorD b3 6 1 (walkDigest w3Cp0)) idxEmpty True) mapHash outPart1
    scanBadFieldTx = stepTx tName [] (scanStateD (cursorD b3 8 1 (walkDigest w3Cp0)) idxEmpty False) mapHash outPart1
    scanCertPhaseTx = stepTx tName [] (scanStateD (cursorD b3 6 0 (walkDigest w3Cp0)) idxEmpty False) mapHash outPart1
    srcNonCanon0 =
      let raw = "\x82\x18\x00\x42\xaa\xbb"
       in sourceD 6 0 "\x00" 0 (blake224 "\x00\xaa\xbb") (toInteger (BS.length raw)) (boundedItemFromBytes 6 0 raw)
    outNonCanon = pendingStateD ownScript (pendingV1D (scanStateD (cursorD (bOf tfNonCanon) 6 1 (walkDigest wNonCanonCp1)) idxEmpty True) [some srcNonCanon0])
    scanNonCanonTx = stepTx tName [] (scanStateD (cursorD (bOf tfNonCanon) 6 1 (walkDigest wNonCanonCp0)) idxEmpty False) mapHash outNonCanon
    scanTrailingTx = stepTx tName [] (scanStateD (cursorD (bOf tfTrailing) 6 1 (walkDigest wTrailingCp0)) idxEmpty False) mapHash outPart1
    scanBadLangTx = stepTx tName [] (scanStateD (cursorD (bOf tfBadLang) 6 1 (walkDigest wBadLangCp0)) idxEmpty False) mapHash outPart1
    scanWrongMapTx = stepTx tName [] st3_0 otherHash outAll3
    scanBadResumeTx = stepTx tName [] st3_0 mapHash (pendingStateD otherHash (pendingV1D st3Done [some srcW0, some srcW1, some srcW2]))

    finValidTx = stepTx tName [] st3Done finishHash st3Done
    finIncompleteTx = stepTx tName [] st3_1 finishHash st3_1
    finWrongNextTx = stepTx tName [] st3Done otherHash st3Done

-- =============================================================================
-- 9. source_finish.main
-- =============================================================================

finishParams :: CurrencySymbol -> [Data]
finishParams thread = [B nextHash, B (symbolBytes thread), B fpPolicy]

sourceFinishCases :: [Case]
sourceFinishCases =
  [ spend params "valid: exhausted non-empty field 6 -> BoundIndexV1" Accept nonEmptyDoneTx (finRed 0 0 opOne cpOne1)
  , spend params "valid: exhausted empty field 6 -> BoundIndexV1" Accept emptyDoneTx (finRed 0 0 opEmpty cpEmpty0)
  , spend params "unexhausted field 6 (complete=False) refused" Reject unexFalseTx (finRed 0 0 opOne cpOne0)
  , spend params "unexhausted field 6 with forged complete=True refused" Reject unexForgedTx (finRed 0 0 opOne cpOne0)
  , spend params "substituted checkpoint bytes refused" Reject nonEmptyDoneTx (finRed 0 0 opOne "\x00")
  , spend params "cursor with field_index /= 6 refused" Reject badField8Tx (finRed 0 0 opOne cpOne1)
  , spend params "cursor in Certifying phase refused" Reject badPhaseTx (finRed 0 0 opOne cpOne1)
  , spend params "wrong next_script_hash refused" Reject wrongNextTx (finRed 0 0 opOne cpOne1)
  , spend params "tampered output source_index refused" Reject badOutIdxTx (finRed 0 0 opOne cpOne1)
  , spend params "ShapeOnly: FinishArgs extra trailing field" (ShapeOnly "only input_index, output_index, opening and checkpoint are read; trailing field is unread") nonEmptyDoneTx (Constr 1 [Constr 0 [I 0, I 0, opOne, B cpOne1, I 9]])
  , spend params "ShapeOnly: FinishArgs wrong constructor tag" (ShapeOnly "one-constructor FinishArgs record has no arm to select; all four fields are checked as before") nonEmptyDoneTx (Constr 1 [Constr 1 [I 0, I 0, opOne, B cpOne1]])
  ]
    <> continueCases "source_finish" params threadCs tName nonEmptyDoneTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in finRed i o opOne cpOne1)
    <> cancelCases finishParams tName (some stOneDone)
  where
    params = finishParams threadCs
    tName = BS.pack srcCat4 <> bytes 28 0x09
    finRed i o op cp = Constr 1 [Constr 0 [I i, I o, op, B cp]]

    wits1 = [versionedScriptCbor 0 "\xaa\xbb"]
    tfOne = mkTxFixture baseBody {bScriptWits = wits1}
    tfEmpty = mkTxFixture baseBody {bScriptWits = []}

    bOne = boundV1D (acceptedSubject tfOne.tfTxId) tfOne.tfCompactNormal False rootA
    bEmpty = boundV1D (acceptedSubject tfEmpty.tfTxId) tfEmpty.tfCompactNormal False rootA

    opOne = witnessOpening tfOne.tfCompactNormal tfOne.tfWitnessSetData (inlineC (tfOne.tfFields !! 6))
    opEmpty = witnessOpening tfEmpty.tfCompactNormal tfEmpty.tfWitnessSetData (inlineC (tfEmpty.tfFields !! 6))

    cpOne0 = walkCpAt tfOne.tfTxId 6 wits1 0
    cpOne1 = walkCpAt tfOne.tfTxId 6 wits1 1
    cpEmpty0 = walkCpAt tfEmpty.tfTxId 6 [] 0

    idxOne = sourceIndexD (singleLeafRoot hashA (serialise (witnessSourceD 0 0 "\xaa\xbb"))) 1
    idxEmpty = sourceIndexD emptyRoot 0

    stOneDone = scanStateD (cursorD bOne 6 1 (walkDigest cpOne1)) idxOne True
    stEmptyDone = scanStateD (cursorD bEmpty 6 1 (walkDigest cpEmpty0)) idxEmpty True

    nonEmptyDoneTx = stepTx tName [] stOneDone nextHash (boundIndexD bOne idxOne)
    emptyDoneTx = stepTx tName [] stEmptyDone nextHash (boundIndexD bEmpty idxEmpty)
    unexFalseTx = stepTx tName [] (scanStateD (cursorD bOne 6 1 (walkDigest cpOne0)) idxEmpty False) nextHash (boundIndexD bOne idxEmpty)
    unexForgedTx = stepTx tName [] (scanStateD (cursorD bOne 6 1 (walkDigest cpOne0)) idxEmpty True) nextHash (boundIndexD bOne idxEmpty)
    badField8Tx = stepTx tName [] (scanStateD (cursorD bOne 8 1 (walkDigest cpOne1)) idxOne True) nextHash (boundIndexD bOne idxOne)
    badPhaseTx = stepTx tName [] (scanStateD (cursorD bOne 6 0 (walkDigest cpOne1)) idxOne True) nextHash (boundIndexD bOne idxOne)
    wrongNextTx = stepTx tName [] stOneDone otherHash (boundIndexD bOne idxOne)
    badOutIdxTx = stepTx tName [] stOneDone nextHash (boundIndexD bOne idxEmpty)
