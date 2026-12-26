{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for all eight @direct_script_derivation/all_purposes_*.main@
validators (P054) against the Aiken build:

* @all_purposes_spend.main@
* @all_purposes_spend_resolve.main@
* @all_purposes_mint_grammar.main@
* @all_purposes_mint.main@
* @all_purposes_observe_open.main@
* @all_purposes_observe.main@
* @all_purposes_receive_grammar.main@
* @all_purposes_receive.main@
-}
module Validators.FaultProofs.DirectScriptDerivationAllPurposes (tests) where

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

apCat4 :: [Word8]
apCat4 = [0, 0, 0, 0x3e]

resolveHash, mintGrammarHash, mintScanHash, observeOpenHash, observeScanHash, receiveGrammarHash, receiveScanHash, otherHash :: ByteString
resolveHash = hash28 0x61
mintGrammarHash = hash28 0x62
mintScanHash = hash28 0x63
observeOpenHash = hash28 0x64
observeScanHash = hash28 0x65
receiveGrammarHash = hash28 0x66
receiveScanHash = hash28 0x67
otherHash = hash28 0x68

hashV3, hashM1, hashNat, hashKey, hashStake :: ByteString
hashV3 = bytes 28 0x22
hashM1 = bytes 28 0x23
hashNat = bytes 28 0x24
hashKey = bytes 28 0x25
hashStake = bytes 28 0x26

txIdA, txIdB, rootA :: ByteString
txIdA = bytes 32 0x33
txIdB = bytes 32 0x55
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

-- | Canonical @LedgerOutputCommitmentV1@ descriptor with an arbitrary address.
outputDescriptorForAddr :: Integer -> ByteString -> ByteString
outputDescriptorForAddr outIdx addr =
  let summary = "\x83" <> h32 rootA <> "\x01\x01"
   in "\x90\x01"
        <> cborUint outIdx
        <> cborUint 50
        <> h32 rootA
        <> cborBytes addr
        <> cborUint 5_000_000
        <> cborUint 0
        <> h32 rootA
        <> cborUint 5
        <> "\x20"
        <> "\x40"
        <> "\x00"
        <> "\x40"
        <> summary
        <> summary
        <> summary

-- | Non-minimal descriptor (@output_index = 7@ encoded as @18 07@) refused by @decode_canonical_schema@.
nonMinimalDescForAddr :: ByteString -> ByteString
nonMinimalDescForAddr addr =
  let raw = outputDescriptorForAddr 7 addr
   in BS.take 2 raw <> "\x18\x07" <> BS.drop 3 raw

-- | Canonical mint field item: @[policy_id, {asset: qty, ...}]@.
mintPolicyItem :: ByteString -> ByteString
mintPolicyItem pol = "\x82\x58\x1c" <> pol <> "\xa1\x41\x61\x01"

-- | Long (>41B) canonical mint item exercising the 41-byte prefix slice in @mint_policy_v1@.
longMintPolicyItem :: ByteString -> ByteString
longMintPolicyItem pol = "\x82\x58\x1c" <> pol <> "\xa2\x48asset001\x01\x48asset002\x02"

-- | Oversized (>15,148B) mint item for tier-3 chunked grammar certification on field 5.
chunkedMintPolicyItem :: ByteString -> ByteString
chunkedMintPolicyItem pol =
  let assetName n = "a" <> be 2 n
      entries = mconcat [cborBytes (assetName i) <> "\x01" | i <- [0 .. 3199 :: Integer]]
   in "\x82\x58\x1c" <> pol <> "\xb9" <> be 2 3200 <> entries

-- | Output item builder with custom map tag, address bytes, and trailing CBOR entries.
outputWith :: Word8 -> ByteString -> ByteString -> ByteString
outputWith mapTag addrBytes trailing =
  BS.singleton mapTag <> "\x00\x58" <> BS.singleton (fromIntegral (BS.length addrBytes)) <> addrBytes <> trailing

stdOutputTrailing :: ByteString
stdOutputTrailing = "\x01\x82\x1a\x00\x1e\x84\x80\xa0"

-- | Oversized (>15,148B) output item for tier-3 chunked grammar certification on field 2.
chunkedOutputItem :: ByteString -> ByteString
chunkedOutputItem payHash =
  outputWith 0xa3 ("\x78" <> payHash) (stdOutputTrailing <> "\x02\x59" <> be 2 15_500 <> bs 15_500 0xcd)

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

-- | Nibble extractor for MPF proof building.
nibbleAt :: ByteString -> Int -> Word8
nibbleAt b idx =
  let byte = BS.index b (idx `div` 2)
   in if even idx then byte `shiftR` 4 else byte .&. 0x0f

-- | Independent MPF 2-leaf root & proof builder for distinct keys.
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

cursorD :: Data -> Integer -> Integer -> ByteString -> Data
cursorD bound fi phaseTag cpDigest =
  Constr 0 [bound, I fi, Constr phaseTag [], B cpDigest]

factsD :: Integer -> Data -> Bool -> Data
factsD bitmap probeOpt reached =
  Constr 0 [I bitmap, probeOpt, boolD reached]

walkStateD :: Data -> Data -> Data -> Bool -> Data
walkStateD cur idx facts complete =
  Constr 0 [cur, idx, facts, boolD complete]

pendingSpendsD :: ByteString -> Data -> [ByteString] -> Data
pendingSpendsD resumeHash st items =
  Constr 0 [B resumeHash, st, List (B <$> items)]

sourceV1D :: Integer -> Integer -> ByteString -> Integer -> ByteString -> Integer -> ByteString -> Data
sourceV1D fi ii key lang sh len comm =
  Constr 0 [I fi, I ii, B key, I lang, B sh, I len, B comm]

execWitnessD :: Data -> Data -> Data
execWitnessD src proof = Constr 0 [src, proof]

spendWitnessD :: ByteString -> Data -> Data -> Data
spendWitnessD descCbor proof execOpt = Constr 0 [B descCbor, proof, execOpt]

stepTx :: ByteString -> [TxInInfo] -> Data -> ByteString -> Data -> Tx
stepTx tName refs inState outHash outState =
  emptyTx
    { inputs = [threadIn tName (stepDatum (some inState))]
    , referenceInputs = refs
    , outputs = [nextOut outHash tName (stepDatum (some outState))]
    , signatories = [prover]
    }

-- Shared source-index fixtures (PlutusV3, MidgardV1, Native) ------------------

srcV3, srcM1, srcNat :: Data
srcV3 = sourceV1D 6 0 "\x00" 3 hashV3 10 (bytes 32 0xa1)
srcM1 = sourceV1D 6 1 "\x01" 128 hashM1 12 (bytes 32 0xa2)
srcNat = sourceV1D 6 2 "\x02" 0 hashNat 8 (bytes 32 0xa3)

srcV3M1Root :: ByteString
srcV3Proof, srcM1Proof :: Data
(srcV3M1Root, srcV3Proof, srcM1Proof) =
  twoLeafMpf (hashV3, serialise srcV3) (hashM1, serialise srcM1)

srcNatV3Root :: ByteString
srcNatProof, srcV3WithNatProof :: Data
(srcNatV3Root, srcNatProof, srcV3WithNatProof) =
  twoLeafMpf (hashNat, serialise srcNat) (hashV3, serialise srcV3)

idxV3M1, idxNatV3, idxV3Only :: Data
idxV3M1 = sourceIndexD srcV3M1Root 2
idxNatV3 = sourceIndexD srcNatV3Root 2
idxV3Only = sourceIndexD (singleLeafRoot hashV3 (serialise srcV3)) 1

wV3, wM1, wNat, wV3WithNat, wV3Only :: Data
wV3 = execWitnessD srcV3 srcV3Proof
wM1 = execWitnessD srcM1 srcM1Proof
wNat = execWitnessD srcNat srcNatProof
wV3WithNat = execWitnessD srcV3 srcV3WithNatProof
wV3Only = execWitnessD srcV3 (List [])

-- =============================================================================
-- Top-level suite
-- =============================================================================

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "DirectScriptDerivation.AllPurposes (P054)"
    [ diff "fraud_proofs/direct_script_derivation/all_purposes_spend.main" spendTakeCases (purposeCases (spendTakeParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/all_purposes_spend_resolve.main" spendResolveCases (purposeCases (spendResolveParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/all_purposes_mint_grammar.main" mintGrammarCases (purposeCases (mintGrammarParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/all_purposes_mint.main" mintCases (purposeCases (mintParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/all_purposes_observe_open.main" observeOpenCases (purposeCases (observeOpenParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/all_purposes_observe.main" observeCases (purposeCases (observeParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/all_purposes_receive_grammar.main" receiveGrammarCases (purposeCases (receiveGrammarParams threadCs))
    , diff "fraud_proofs/direct_script_derivation/all_purposes_receive.main" receiveCases (purposeCases (receiveParams threadCs))
    ]
  where
    diff :: Text -> [Case] -> [Case] -> TestTree
    diff title spendCases elseCases =
      testGroup
        (show title)
        [ differentialPort ledger (title <> ".spend") spendCases
        , differentialPort ledger (title <> ".else") elseCases
        ]

-- =============================================================================
-- 1. all_purposes_spend.main
-- =============================================================================

spendTakeParams :: CurrencySymbol -> [Data]
spendTakeParams thread = [B resolveHash, B (symbolBytes thread), B fpPolicy]

spendTakeCases :: [Case]
spendTakeCases =
  [ spend params "valid: take 1 of 2 spends (incomplete, inline)" Accept take1Tx (takeRed 0 0 opInl cp0 1)
  , spend params "valid: take remaining 1 of 2 spends (complete)" Accept take2ndTx (takeRed 0 0 opInl cp1 1)
  , spend params "valid: take all 2 spends in one batch (complete)" Accept takeAllTx (takeRed 0 0 opInl cp0 2)
  , spend params "valid: tier-2 RawUtxo carriage" Accept takeRawTx (takeRed 0 0 opRaw cp0 2)
  , spend params "count = 0 refused" Reject count0EchoTx (takeRed 0 0 opInl cp0 0)
  , spend params "negative count refused" Reject take1Tx (takeRed 0 0 opInl cp0 (-1))
  , spend params "count > remaining (3 of 2) refused" Reject takeAllTx (takeRed 0 0 opInl cp0 3)
  , spend params "taking from exhausted spend cursor refused" Reject exhaustedTx (takeRed 0 0 opInl cp2 1)
  , spend params "cursor with field_index /= 0 refused" Reject badFieldTx (takeRed 0 0 opInl cp0 1)
  , spend params "cursor in Certifying phase refused" Reject badPhaseTx (takeRed 0 0 opInl cp0 1)
  , spend params "substituted checkpoint bytes refused" Reject take1Tx (takeRed 0 0 opInl "\x00" 1)
  , spend params "wrong resolve_script_hash refused" Reject wrongResolveTx (takeRed 0 0 opInl cp0 1)
  , spend params "tampered resume_script_hash in PendingSpendsV1 refused" Reject badResumeTx (takeRed 0 0 opInl cp0 1)
  , spend params "tampered pending list in PendingSpendsV1 refused" Reject badPendingTx (takeRed 0 0 opInl cp0 1)
  , spend params "tampered complete flag in PendingSpendsV1 refused" Reject badCompleteTx (takeRed 0 0 opInl cp0 1)
  , spend params "ShapeOnly: SpendTakeArgsV1 extra trailing field" (ShapeOnly "only the five SpendTakeArgsV1 fields are read; trailing field is unread") take1Tx (Constr 1 [Constr 0 [I 0, I 0, opInl, B cp0, I 1, I 9]])
  , spend params "ShapeOnly: SpendTakeArgsV1 wrong constructor tag" (ShapeOnly "one-constructor SpendTakeArgsV1 record has no arm to select; all five fields are checked as before") take1Tx (Constr 1 [Constr 1 [I 0, I 0, opInl, B cp0, I 1]])
  ]
    <> continueCases "all_purposes_spend" params threadCs tName take1Tx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress resolveHash) tx) in takeRed i o opInl cp0 1)
    <> cancelCases spendTakeParams tName (some st0)
  where
    params = spendTakeParams threadCs
    tName = BS.pack apCat4 <> bytes 28 0x01
    takeRed i o op cp n = Constr 1 [Constr 0 [I i, I o, op, B cp, I n]]

    inp0 = inputItem txIdA 0
    inp1 = inputItem txIdB 2
    inps = [inp0, inp1]
    tf = mkTxFixture baseBody {bInputs = inps}
    b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False rootA

    opInl = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 0))
    opRaw = bodyOpening tf.tfCompactNormal (rawC 0)
    rawRefs = [rawIn 0 (B (tf.tfFields !! 0))]

    cp0 = walkCpAt tf.tfTxId 0 inps 0
    cp1 = walkCpAt tf.tfTxId 0 inps 1
    cp2 = walkCpAt tf.tfTxId 0 inps 2

    f0 = factsD 0 (some (B hashV3)) False
    st0 = walkStateD (cursorD b 0 1 (walkDigest cp0)) idxV3M1 f0 False
    st1 = walkStateD (cursorD b 0 1 (walkDigest cp1)) idxV3M1 f0 False
    st2 = walkStateD (cursorD b 0 1 (walkDigest cp2)) idxV3M1 f0 True

    take1Tx = stepTx tName [] st0 resolveHash (pendingSpendsD ownScript st1 [inp0])
    take2ndTx = stepTx tName [] st1 resolveHash (pendingSpendsD ownScript st2 [inp1])
    takeAllTx = stepTx tName [] st0 resolveHash (pendingSpendsD ownScript st2 [inp0, inp1])
    takeRawTx = stepTx tName rawRefs st0 resolveHash (pendingSpendsD ownScript st2 [inp0, inp1])
    count0EchoTx = stepTx tName [] st0 resolveHash (pendingSpendsD ownScript st0 [])
    exhaustedTx = stepTx tName [] st2 resolveHash (pendingSpendsD ownScript st2 [inp0])
    badFieldTx = stepTx tName [] (walkStateD (cursorD b 3 1 (walkDigest cp0)) idxV3M1 f0 False) resolveHash (pendingSpendsD ownScript st1 [inp0])
    badPhaseTx = stepTx tName [] (walkStateD (cursorD b 0 0 (walkDigest cp0)) idxV3M1 f0 False) resolveHash (pendingSpendsD ownScript st1 [inp0])
    wrongResolveTx = stepTx tName [] st0 otherHash (pendingSpendsD ownScript st1 [inp0])
    badResumeTx = stepTx tName [] st0 resolveHash (pendingSpendsD otherHash st1 [inp0])
    badPendingTx = stepTx tName [] st0 resolveHash (pendingSpendsD ownScript st1 [inp1])
    badCompleteTx = stepTx tName [] st0 resolveHash (pendingSpendsD ownScript (walkStateD (cursorD b 0 1 (walkDigest cp1)) idxV3M1 f0 True) [inp0])

-- =============================================================================
-- 2. all_purposes_spend_resolve.main
-- =============================================================================

spendResolveParams :: CurrencySymbol -> [Data]
spendResolveParams thread = [B mintGrammarHash, B (symbolBytes thread)]

spendResolveCases :: [Case]
spendResolveCases =
  [ spend params "valid: single script spend (PlutusV3, incomplete -> resume_script_hash)" Accept v3IncompTx (resRed 0 0 [wSpendV3])
  , spend params "valid: single script spend (MidgardV1, complete -> mint_grammar)" Accept m1CompTx (resRed 0 0 [wSpendM1])
  , spend params "valid: single native script spend sets probe_reached without bitmap bit" Accept natProbeTx (resRed 0 0 [wSpendNat])
  , spend params "valid: single key-locked spend (execution = None)" Accept keyOnlyTx (resRed 0 0 [wSpendKey])
  , spend params "valid: 2-item batch [BaseScript(V3), Key] with 2-leaf event_pre_root" Accept batchScriptKeyTx (resRed 0 0 [wBatchBaseV3, wBatchKey])
  , spend params "valid: 2-item batch [Script(V3), Script(M1)] sets bitmap 3 and probe_reached" Accept batchV3M1Tx (resRed 0 0 [wBatchV3, wBatchM1])
  , spend params "valid: idempotent language bits (V3 on 1, M1 on 2, probe stays True)" Accept idempTx (resRed 0 0 [wBatchV3, wBatchM1])
  , spend params "valid: empty pending [] and witnesses [] accepted" Accept emptyBatchTx (resRed 0 0 [])
  , spend params "script-locked spend with execution = None refused" Reject v3IncompTx (resRed 0 0 [spendWitnessD descV3 (List []) none])
  , spend params "key-locked spend with execution = Some refused" Reject keyOnlyTx (resRed 0 0 [spendWitnessD descKey (List []) (some wV3)])
  , spend params "fewer witnesses than pending refused" Reject batchScriptKeyTx (resRed 0 0 [wBatchBaseV3])
  , spend params "extra witness past pending refused" Reject v3IncompTx (resRed 0 0 [wSpendV3, wSpendKey])
  , spend params "non-minimal descriptor (18 07) refused by decode_canonical_schema" Reject nonMinDescTx (resRed 0 0 [spendWitnessD nonMinDesc7 (List []) (some wV3)])
  , spend params "descriptor output_index /= input output_index refused" Reject outIdxMismatchTx (resRed 0 0 [spendWitnessD descOutIdx9 (List []) (some wV3)])
  , spend params "substituted descriptor (MPF proof fails) refused" Reject v3IncompTx (resRed 0 0 [spendWitnessD descKey (List []) (some wV3)])
  , spend params "malformed spend input item CBOR refused" Reject badItemTx (resRed 0 0 [wSpendV3])
  , spend params "wrong witness.source.script_hash refused" Reject v3IncompTx (resRed 0 0 [spendWitnessD descV3 (List []) (some wM1)])
  , spend params "substituted source proof (wrong source_index MPF) refused" Reject v3IncompTx (resRed 0 0 [spendWitnessD descV3 (List []) (some (execWitnessD srcV3 (List [])))])
  , spend params "wrong output hash when incomplete (mint_grammar instead of resume) refused" Reject badHashIncompTx (resRed 0 0 [wSpendV3])
  , spend params "wrong output hash when complete (resume instead of mint_grammar) refused" Reject badHashCompTx (resRed 0 0 [wSpendM1])
  , spend params "tampered output language_bitmap refused" Reject badBitmapTx (resRed 0 0 [wSpendV3])
  , spend params "tampered output probe_reached refused" Reject badProbeTx (resRed 0 0 [wSpendNat])
  , spend params "ShapeOnly: SpendResolveArgsV1 extra trailing field" (ShapeOnly "only input_index, output_index and witnesses are read; trailing field is unread") v3IncompTx (Constr 1 [Constr 0 [I 0, I 0, List [wSpendV3], I 9]])
  , spend params "ShapeOnly: SpendResolveArgsV1 wrong constructor tag" (ShapeOnly "one-constructor SpendResolveArgsV1 record has no arm to select; all three fields are checked as before") v3IncompTx (Constr 1 [Constr 1 [I 0, I 0, List [wSpendV3]]])
  ]
    <> continueCases "all_purposes_spend_resolve" params threadCs tName v3IncompTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress resumeHash) tx) in resRed i o [wSpendV3])
    <> cancelCases spendResolveParams tName (some pendV3Incomp)
  where
    params = spendResolveParams threadCs
    tName = BS.pack apCat4 <> bytes 28 0x02
    resRed i o ws = Constr 1 [Constr 0 [I i, I o, List ws]]
    resumeHash = hash28 0x69

    inp0 = inputItem txIdA 0
    inp1 = inputItem txIdB 2
    inp7 = inputItem txIdA 7
    tf = mkTxFixture baseBody {bInputs = [inp0, inp1]}
    cp1 = walkCpAt tf.tfTxId 0 [inp0, inp1] 1
    cp2 = walkCpAt tf.tfTxId 0 [inp0, inp1] 2

    addrScriptV3 = "\x70" <> hashV3
    addrBaseScriptV3 = "\x10" <> hashV3 <> hashStake
    addrScriptM1 = "\x78" <> hashM1
    addrScriptNat = "\x70" <> hashNat
    addrKey = "\x60" <> hashKey

    descV3 = outputDescriptorForAddr 0 addrScriptV3
    descBaseV3 = outputDescriptorForAddr 0 addrBaseScriptV3
    descM1 = outputDescriptorForAddr 2 addrScriptM1
    descNat = outputDescriptorForAddr 0 addrScriptNat
    descKey = outputDescriptorForAddr 2 addrKey
    descOutIdx9 = outputDescriptorForAddr 9 addrScriptV3
    nonMinDesc7 = nonMinimalDescForAddr addrScriptV3

    rootV3 = singleLeafRoot inp0 descV3
    rootM1 = singleLeafRoot inp1 descM1
    rootNat = singleLeafRoot inp0 descNat
    rootKey = singleLeafRoot inp1 descKey
    rootOutIdx9 = singleLeafRoot inp0 descOutIdx9
    rootNonMin7 = singleLeafRoot inp7 nonMinDesc7
    (rootBaseV3Key, prfBaseV3, prfKey) = twoLeafMpf (inp0, descBaseV3) (inp1, descKey)
    (rootV3M1Pre, prfPreV3, prfPreM1) = twoLeafMpf (inp0, descV3) (inp1, descM1)

    mkCur preRoot cp = cursorD (boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False preRoot) 0 1 (walkDigest cp)

    wSpendV3 = spendWitnessD descV3 (List []) (some wV3)
    wSpendM1 = spendWitnessD descM1 (List []) (some wM1)
    wSpendNat = spendWitnessD descNat (List []) (some wNat)
    wSpendKey = spendWitnessD descKey (List []) none
    wBatchBaseV3 = spendWitnessD descBaseV3 prfBaseV3 (some wV3)
    wBatchKey = spendWitnessD descKey prfKey none
    wBatchV3 = spendWitnessD descV3 prfPreV3 (some wV3)
    wBatchM1 = spendWitnessD descM1 prfPreM1 (some wM1)

    stV3In = walkStateD (mkCur rootV3 cp1) idxV3M1 (factsD 0 none False) False
    stV3Out = walkStateD (mkCur rootV3 cp1) idxV3M1 (factsD 1 none False) False
    pendV3Incomp = pendingSpendsD resumeHash stV3In [inp0]
    v3IncompTx = stepTx tName [] pendV3Incomp resumeHash stV3Out

    stM1In = walkStateD (mkCur rootM1 cp2) idxV3M1 (factsD 0 none False) True
    stM1Out = walkStateD (mkCur rootM1 cp2) idxV3M1 (factsD 2 none False) True
    m1CompTx = stepTx tName [] (pendingSpendsD resumeHash stM1In [inp1]) mintGrammarHash stM1Out

    stNatIn = walkStateD (mkCur rootNat cp1) idxNatV3 (factsD 0 (some (B hashNat)) False) False
    stNatOut = walkStateD (mkCur rootNat cp1) idxNatV3 (factsD 0 (some (B hashNat)) True) False
    natProbeTx = stepTx tName [] (pendingSpendsD resumeHash stNatIn [inp0]) resumeHash stNatOut

    stKeyIn = walkStateD (mkCur rootKey cp2) idxV3M1 (factsD 1 none False) True
    keyOnlyTx = stepTx tName [] (pendingSpendsD resumeHash stKeyIn [inp1]) mintGrammarHash stKeyIn

    stBskIn = walkStateD (mkCur rootBaseV3Key cp2) idxV3M1 (factsD 0 none False) True
    stBskOut = walkStateD (mkCur rootBaseV3Key cp2) idxV3M1 (factsD 1 none False) True
    batchScriptKeyTx = stepTx tName [] (pendingSpendsD resumeHash stBskIn [inp0, inp1]) mintGrammarHash stBskOut

    stBvmIn = walkStateD (mkCur rootV3M1Pre cp2) idxV3M1 (factsD 0 (some (B hashM1)) False) True
    stBvmOut = walkStateD (mkCur rootV3M1Pre cp2) idxV3M1 (factsD 3 (some (B hashM1)) True) True
    batchV3M1Tx = stepTx tName [] (pendingSpendsD resumeHash stBvmIn [inp0, inp1]) mintGrammarHash stBvmOut

    stIdempIn = walkStateD (mkCur rootV3M1Pre cp2) idxV3M1 (factsD 3 (some (B hashKey)) True) True
    idempTx = stepTx tName [] (pendingSpendsD resumeHash stIdempIn [inp0, inp1]) mintGrammarHash stIdempIn

    emptyBatchTx = stepTx tName [] (pendingSpendsD resumeHash stKeyIn []) mintGrammarHash stKeyIn

    stNonMinIn = walkStateD (mkCur rootNonMin7 cp1) idxV3M1 (factsD 0 none False) False
    stNonMinOut = walkStateD (mkCur rootNonMin7 cp1) idxV3M1 (factsD 1 none False) False
    nonMinDescTx = stepTx tName [] (pendingSpendsD resumeHash stNonMinIn [inp7]) resumeHash stNonMinOut

    stOutIdxIn = walkStateD (mkCur rootOutIdx9 cp1) idxV3M1 (factsD 0 none False) False
    stOutIdxOut = walkStateD (mkCur rootOutIdx9 cp1) idxV3M1 (factsD 1 none False) False
    outIdxMismatchTx = stepTx tName [] (pendingSpendsD resumeHash stOutIdxIn [inp0]) resumeHash stOutIdxOut

    badItemTx = stepTx tName [] (pendingSpendsD resumeHash stV3In ["\x00"]) resumeHash stV3Out
    badHashIncompTx = stepTx tName [] pendV3Incomp mintGrammarHash stV3Out
    badHashCompTx = stepTx tName [] (pendingSpendsD resumeHash stM1In [inp1]) resumeHash stM1Out
    badBitmapTx = stepTx tName [] pendV3Incomp resumeHash (walkStateD (mkCur rootV3 cp1) idxV3M1 (factsD 3 none False) False)
    badProbeTx = stepTx tName [] (pendingSpendsD resumeHash stNatIn [inp0]) resumeHash (walkStateD (mkCur rootNat cp1) idxNatV3 (factsD 0 (some (B hashNat)) False) False)

-- =============================================================================
-- 3. all_purposes_mint_grammar.main
-- =============================================================================

mintGrammarParams :: CurrencySymbol -> [Data]
mintGrammarParams thread = [B mintScanHash, B observeOpenHash, B (symbolBytes thread), B fpPolicy]

mintGrammarCases :: [Case]
mintGrammarCases =
  [ spend params "valid Open: exhausted field 0 -> field 5 Certifying (non-empty)" Accept openNonEmptyTx (openRed 0 0 opM2)
  , spend params "valid Open: exhausted field 0 -> field 5 Certifying (empty)" Accept openEmptyTx (openRed 0 0 opM0)
  , spend params "valid Open: tier-3 chunked (>15,148 B) mint field" Accept openChunkTx (openRed 0 0 opChunk)
  , spend params "valid Certify: partial batch (1 of 2) loops to ownScript" Accept certPartTx (certRed 0 0 opM2 gcM2_0 1)
  , spend params "valid Certify: completes non-empty field 5 -> mint_scan" Accept certDoneNonEmptyTx (certRed 0 0 opM2 gcM2_1 1)
  , spend params "valid Certify: completes empty field 5 -> observe_open" Accept certDoneEmptyTx (certRed 0 0 opM0 gcM0_0 1)
  , spend params "valid Certify: tier-3 chunked (>15,148 B) mint field completion" Accept certChunkTx (certRed 0 0 opChunk gcChunk0 1)
  , spend params "Open: incomplete field 0 refused" Reject openIncompTx (openRed 0 0 opM2)
  , spend params "Open: wrong previous_field (3 /= 0) refused" Reject openBadPrevTx (openRed 0 0 opM2)
  , spend params "Open: wrong target hash (mint_scan instead of ownScript) refused" Reject openBadTargetTx (openRed 0 0 opM2)
  , spend params "Certify: budget = 0 refused" Reject certBudget0EchoTx (certRed 0 0 opM2 gcM2_0 0)
  , spend params "Certify: negative budget refused" Reject certPartTx (certRed 0 0 opM2 gcM2_0 (-1))
  , spend params "Certify: wrong field_index (2 /= 5) refused" Reject certBadFieldTx (certRed 0 0 opM2 gcM2_0 1)
  , spend params "Certify: Walking phase refused" Reject certBadPhaseTx (certRed 0 0 opM2 gcM2_0 1)
  , spend params "Certify: substituted checkpoint bytes refused" Reject certPartTx (certRed 0 0 opM2 "\x00" 1)
  , spend params "Certify: wrong target hash (observe_open on non-empty) refused" Reject certBadNonEmptyTargetTx (certRed 0 0 opM2 gcM2_1 1)
  , spend params "Certify: wrong target hash (mint_scan on empty) refused" Reject certBadEmptyTargetTx (certRed 0 0 opM0 gcM0_0 1)
  , spend params "Certify: wrong target hash (mint_scan while still Certifying) refused" Reject certBadPartTargetTx (certRed 0 0 opM2 gcM2_0 1)
  , spend params "ShapeOnly: Open arm extra trailing field" (ShapeOnly "only input_index, output_index and opening are read on Open; trailing field is unread") openNonEmptyTx (Constr 1 [Constr 0 [I 0, I 0, opM2, I 9]])
  , spend params "ShapeOnly: Certify arm extra trailing field" (ShapeOnly "only input_index, output_index, opening, checkpoint_bytes and budget are read on Certify; trailing field is unread") certPartTx (Constr 1 [Constr 1 [I 0, I 0, opM2, B gcM2_0, I 1, I 9]])
  ]
    <> continueCases "all_purposes_mint_grammar" params threadCs tName certDoneNonEmptyTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress mintScanHash) tx) in certRed i o opM2 gcM2_1 1)
    <> cancelCases mintGrammarParams tName (some stPrev2Done)
  where
    params = mintGrammarParams threadCs
    tName = BS.pack apCat4 <> bytes 28 0x03
    openRed i o op = Constr 1 [Constr 0 [I i, I o, op]]
    certRed i o op cp bgt = Constr 1 [Constr 1 [I i, I o, op, B cp, I bgt]]

    m2Items = [mintPolicyItem hashV3, longMintPolicyItem hashM1]
    mChunkItems = [chunkedMintPolicyItem hashV3]
    tf2 = mkTxFixture baseBody {bMint = m2Items}
    tf0 = mkTxFixture baseBody {bMint = []}
    tfChunk = mkTxFixture baseBody {bMint = mChunkItems}

    b2 = boundV1D (acceptedSubject tf2.tfTxId) tf2.tfCompactNormal False rootA
    b0 = boundV1D (acceptedSubject tf0.tfTxId) tf0.tfCompactNormal False rootA
    bChunk = boundV1D (acceptedSubject tfChunk.tfTxId) tfChunk.tfCompactNormal False rootA

    opM2 = bodyOpening tf2.tfCompactNormal (inlineC (tf2.tfFields !! 5))
    opM0 = bodyOpening tf0.tfCompactNormal (inlineC (tf0.tfFields !! 5))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 5
    opChunk = bodyOpening tfChunk.tfCompactNormal chunkCarriage

    gcM2_0 = grammarCpAt tf2.tfTxId 5 m2Items 0
    gcM2_1 = grammarCpAt tf2.tfTxId 5 m2Items 1
    wcM2_0 = walkCpAt tf2.tfTxId 5 m2Items 0
    gcM0_0 = grammarCpAt tf0.tfTxId 5 [] 0
    wcM0_0 = walkCpAt tf0.tfTxId 5 [] 0
    gcChunk0 = grammarCpAt tfChunk.tfTxId 5 mChunkItems 0
    wcChunk0 = walkCpAt tfChunk.tfTxId 5 mChunkItems 0

    fCarry = factsD 1 (some (B hashM1)) False
    stPrev2Done = walkStateD (cursorD b2 0 1 (bytes 32 0xaa)) idxV3M1 fCarry True
    stPrev0Done = walkStateD (cursorD b0 0 1 (bytes 32 0xaa)) idxV3M1 fCarry True
    stPrevChunkDone = walkStateD (cursorD bChunk 0 1 (bytes 32 0xaa)) idxV3M1 fCarry True

    stCertM2_0 = walkStateD (cursorD b2 5 0 (grammarDigest gcM2_0)) idxV3M1 fCarry False
    stCertM2_1 = walkStateD (cursorD b2 5 0 (grammarDigest gcM2_1)) idxV3M1 fCarry False
    stWalkM2_0 = walkStateD (cursorD b2 5 1 (walkDigest wcM2_0)) idxV3M1 fCarry False

    stCertM0_0 = walkStateD (cursorD b0 5 0 (grammarDigest gcM0_0)) idxV3M1 fCarry False
    stWalkM0_0 = walkStateD (cursorD b0 5 1 (walkDigest wcM0_0)) idxV3M1 fCarry True

    stCertChunk0 = walkStateD (cursorD bChunk 5 0 (grammarDigest gcChunk0)) idxV3M1 fCarry False
    stWalkChunk0 = walkStateD (cursorD bChunk 5 1 (walkDigest wcChunk0)) idxV3M1 fCarry False

    openNonEmptyTx = stepTx tName [] stPrev2Done ownScript stCertM2_0
    openEmptyTx = stepTx tName [] stPrev0Done ownScript stCertM0_0
    openChunkTx = stepTx tName chunkRefs stPrevChunkDone ownScript stCertChunk0
    certPartTx = stepTx tName [] stCertM2_0 ownScript stCertM2_1
    certBudget0EchoTx = stepTx tName [] stCertM2_0 ownScript stCertM2_0
    certDoneNonEmptyTx = stepTx tName [] stCertM2_1 mintScanHash stWalkM2_0
    certDoneEmptyTx = stepTx tName [] stCertM0_0 observeOpenHash stWalkM0_0
    certChunkTx = stepTx tName chunkRefs stCertChunk0 mintScanHash stWalkChunk0

    openIncompTx = stepTx tName [] (walkStateD (cursorD b2 0 1 (bytes 32 0xaa)) idxV3M1 fCarry False) ownScript stCertM2_0
    openBadPrevTx = stepTx tName [] (walkStateD (cursorD b2 3 1 (bytes 32 0xaa)) idxV3M1 fCarry True) ownScript stCertM2_0
    openBadTargetTx = stepTx tName [] stPrev2Done mintScanHash stCertM2_0
    certBadFieldTx = stepTx tName [] (walkStateD (cursorD b2 2 0 (grammarDigest gcM2_0)) idxV3M1 fCarry False) ownScript stCertM2_1
    certBadPhaseTx = stepTx tName [] (walkStateD (cursorD b2 5 1 (grammarDigest gcM2_0)) idxV3M1 fCarry False) ownScript stCertM2_1
    certBadNonEmptyTargetTx = stepTx tName [] stCertM2_1 observeOpenHash stWalkM2_0
    certBadEmptyTargetTx = stepTx tName [] stCertM0_0 mintScanHash stWalkM0_0
    certBadPartTargetTx = stepTx tName [] stCertM2_0 mintScanHash stCertM2_1

-- =============================================================================
-- 4. all_purposes_mint.main
-- =============================================================================

mintParams :: CurrencySymbol -> [Data]
mintParams thread = [B observeOpenHash, B (symbolBytes thread), B fpPolicy]

mintCases :: [Case]
mintCases =
  [ spend params "valid: partial batch (1 of 2 policies, V3) loops to ownScript" Accept part1Tx (mintRed 0 0 opM2 cp0 [wV3])
  , spend params "valid: completing 2nd policy (>41B long item, M1 + probe) -> observe_open" Accept part2Tx (mintRed 0 0 opM2 cp1 [wM1])
  , spend params "valid: single batch 2 policies [V3, M1] + tier-2 RawUtxo" Accept allRawTx (mintRed 0 0 opRaw cp0 [wV3, wM1])
  , spend params "valid: native + PlutusV3 mint policies [Nat, V3] -> bitmap 1, probe_reached" Accept natMintTx (mintRed 0 0 opNat cpNat0 [wNat, wV3WithNat])
  , spend params "valid: repeated V3/M1 bits remain idempotent (bitmap 3)" Accept idempTx (mintRed 0 0 opM2 cp0 [wV3, wM1])
  , spend params "empty witnesses [] refused" Reject emptyWitsEchoTx (mintRed 0 0 opM2 cp0 [])
  , spend params "too many witnesses (3 for 2 items) refused" Reject allTx (mintRed 0 0 opM2 cp0 [wV3, wM1, wV3])
  , spend params "walking exhausted mint cursor refused" Reject exhaustedTx (mintRed 0 0 opM2 cp2 [wV3])
  , spend params "cursor with field_index /= 5 refused" Reject badFieldTx (mintRed 0 0 opM2 cp0 [wV3])
  , spend params "cursor in Certifying phase refused" Reject badPhaseTx (mintRed 0 0 opM2 cp0 [wV3])
  , spend params "malformed mint header (empty asset map a0) refused" Reject badMintMapTx (mintRed 0 0 opBadMap cpBadMap0 [wV3])
  , spend params "wrong witness.source.script_hash /= policy_id refused" Reject part1Tx (mintRed 0 0 opM2 cp0 [wM1])
  , spend params "wrong output hash while incomplete (observe_open instead of ownScript) refused" Reject badHashIncompTx (mintRed 0 0 opM2 cp0 [wV3])
  , spend params "wrong output hash when complete (ownScript instead of observe_open) refused" Reject badHashCompTx (mintRed 0 0 opM2 cp1 [wM1])
  , spend params "tampered output facts refused" Reject badFactsTx (mintRed 0 0 opM2 cp0 [wV3])
  , spend params "ShapeOnly: ExecutionArgsV1 extra trailing field" (ShapeOnly "only the five ExecutionArgsV1 fields are read; trailing field is unread") part1Tx (Constr 1 [Constr 0 [I 0, I 0, opM2, B cp0, List [wV3], I 9]])
  , spend params "ShapeOnly: ExecutionArgsV1 wrong constructor tag" (ShapeOnly "one-constructor ExecutionArgsV1 record has no arm to select; all five fields are checked as before") part1Tx (Constr 1 [Constr 1 [I 0, I 0, opM2, B cp0, List [wV3]]])
  ]
    <> continueCases "all_purposes_mint" params threadCs tName part2Tx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress observeOpenHash) tx) in mintRed i o opM2 cp1 [wM1])
    <> cancelCases mintParams tName (some st0)
  where
    params = mintParams threadCs
    tName = BS.pack apCat4 <> bytes 28 0x04
    mintRed i o op cp ws = Constr 1 [Constr 0 [I i, I o, op, B cp, List ws]]

    items = [mintPolicyItem hashV3, longMintPolicyItem hashM1]
    natItems = [mintPolicyItem hashNat, mintPolicyItem hashV3]
    badMapItems = ["\x82\x58\x1c" <> hashV3 <> "\xa0"]

    tf = mkTxFixture baseBody {bMint = items}
    tfNat = mkTxFixture baseBody {bMint = natItems}
    tfBadMap = mkTxFixture baseBody {bMint = badMapItems}

    b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False rootA
    bNat = boundV1D (acceptedSubject tfNat.tfTxId) tfNat.tfCompactNormal False rootA
    bBadMap = boundV1D (acceptedSubject tfBadMap.tfTxId) tfBadMap.tfCompactNormal False rootA

    opM2 = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 5))
    opRaw = bodyOpening tf.tfCompactNormal (rawC 0)
    rawRefs = [rawIn 0 (B (tf.tfFields !! 5))]
    opNat = bodyOpening tfNat.tfCompactNormal (inlineC (tfNat.tfFields !! 5))
    opBadMap = bodyOpening tfBadMap.tfCompactNormal (inlineC (tfBadMap.tfFields !! 5))

    cp0 = walkCpAt tf.tfTxId 5 items 0
    cp1 = walkCpAt tf.tfTxId 5 items 1
    cp2 = walkCpAt tf.tfTxId 5 items 2
    cpNat0 = walkCpAt tfNat.tfTxId 5 natItems 0
    cpNat2 = walkCpAt tfNat.tfTxId 5 natItems 2
    cpBadMap0 = walkCpAt tfBadMap.tfTxId 5 badMapItems 0
    cpBadMap1 = walkCpAt tfBadMap.tfTxId 5 badMapItems 1

    st0 = walkStateD (cursorD b 5 1 (walkDigest cp0)) idxV3M1 (factsD 0 (some (B hashM1)) False) False
    st1 = walkStateD (cursorD b 5 1 (walkDigest cp1)) idxV3M1 (factsD 1 (some (B hashM1)) False) False
    st2 = walkStateD (cursorD b 5 1 (walkDigest cp2)) idxV3M1 (factsD 3 (some (B hashM1)) True) True

    part1Tx = stepTx tName [] st0 ownScript st1
    part2Tx = stepTx tName [] st1 observeOpenHash st2
    allTx = stepTx tName [] st0 observeOpenHash st2
    allRawTx = stepTx tName rawRefs st0 observeOpenHash st2

    stNat0 = walkStateD (cursorD bNat 5 1 (walkDigest cpNat0)) idxNatV3 (factsD 0 (some (B hashNat)) False) False
    stNat2 = walkStateD (cursorD bNat 5 1 (walkDigest cpNat2)) idxNatV3 (factsD 1 (some (B hashNat)) True) True
    natMintTx = stepTx tName [] stNat0 observeOpenHash stNat2

    stIdemp0 = walkStateD (cursorD b 5 1 (walkDigest cp0)) idxV3M1 (factsD 3 none True) False
    stIdemp2 = walkStateD (cursorD b 5 1 (walkDigest cp2)) idxV3M1 (factsD 3 none True) True
    idempTx = stepTx tName [] stIdemp0 observeOpenHash stIdemp2

    exhaustedTx = stepTx tName [] st2 observeOpenHash st2
    emptyWitsEchoTx = stepTx tName [] st0 ownScript st0
    badFieldTx = stepTx tName [] (walkStateD (cursorD b 2 1 (walkDigest cp0)) idxV3M1 (factsD 0 (some (B hashM1)) False) False) ownScript st1
    badPhaseTx = stepTx tName [] (walkStateD (cursorD b 5 0 (walkDigest cp0)) idxV3M1 (factsD 0 (some (B hashM1)) False) False) ownScript st1
    badMintMapTx =
      stepTx
        tName
        []
        (walkStateD (cursorD bBadMap 5 1 (walkDigest cpBadMap0)) idxV3M1 (factsD 0 none False) False)
        observeOpenHash
        (walkStateD (cursorD bBadMap 5 1 (walkDigest cpBadMap1)) idxV3M1 (factsD 1 none False) True)
    badHashIncompTx = stepTx tName [] st0 observeOpenHash st1
    badHashCompTx = stepTx tName [] st1 ownScript st2
    badFactsTx = stepTx tName [] st0 ownScript (walkStateD (cursorD b 5 1 (walkDigest cp1)) idxV3M1 (factsD 2 (some (B hashM1)) False) False)

-- =============================================================================
-- 5. all_purposes_observe_open.main
-- =============================================================================

observeOpenParams :: CurrencySymbol -> [Data]
observeOpenParams thread = [B observeScanHash, B receiveGrammarHash, B (symbolBytes thread), B fpPolicy]

observeOpenCases :: [Case]
observeOpenCases =
  [ spend params "valid: exhausted field 5 -> non-empty field 3 -> observe_scan" Accept openNonEmptyTx (openRed 0 0 opObs2)
  , spend params "valid: exhausted field 5 -> empty field 3 -> receive_grammar" Accept openEmptyTx (openRed 0 0 opObs0)
  , spend params "valid: tier-2 RawUtxo carriage" Accept openRawTx (openRed 0 0 opRaw)
  , spend params "incomplete field 5 refused" Reject incompTx (openRed 0 0 opObs2)
  , spend params "wrong previous_field (0 /= 5) refused" Reject badPrevTx (openRed 0 0 opObs2)
  , spend params "wrong target hash (receive_grammar on non-empty) refused" Reject badNonEmptyTargetTx (openRed 0 0 opObs2)
  , spend params "wrong target hash (observe_scan on empty) refused" Reject badEmptyTargetTx (openRed 0 0 opObs0)
  , spend params "tampered output facts refused" Reject badFactsTx (openRed 0 0 opObs2)
  , spend params "ShapeOnly: OpenArgsV1 extra trailing field" (ShapeOnly "only input_index, output_index and opening are read; trailing field is unread") openNonEmptyTx (Constr 1 [Constr 0 [I 0, I 0, opObs2, I 9]])
  , spend params "ShapeOnly: OpenArgsV1 wrong constructor tag" (ShapeOnly "one-constructor OpenArgsV1 record has no arm to select; all three fields are checked as before") openNonEmptyTx (Constr 1 [Constr 1 [I 0, I 0, opObs2]])
  ]
    <> continueCases "all_purposes_observe_open" params threadCs tName openNonEmptyTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress observeScanHash) tx) in openRed i o opObs2)
    <> cancelCases observeOpenParams tName (some stPrev2)
  where
    params = observeOpenParams threadCs
    tName = BS.pack apCat4 <> bytes 28 0x05
    openRed i o op = Constr 1 [Constr 0 [I i, I o, op]]

    obs2 = [hashV3, hashM1]
    tf2 = mkTxFixture baseBody {bObservers = obs2}
    tf0 = mkTxFixture baseBody {bObservers = []}

    b2 = boundV1D (acceptedSubject tf2.tfTxId) tf2.tfCompactNormal False rootA
    b0 = boundV1D (acceptedSubject tf0.tfTxId) tf0.tfCompactNormal False rootA

    opObs2 = bodyOpening tf2.tfCompactNormal (inlineC (tf2.tfFields !! 3))
    opRaw = bodyOpening tf2.tfCompactNormal (rawC 0)
    rawRefs = [rawIn 0 (B (tf2.tfFields !! 3))]
    opObs0 = bodyOpening tf0.tfCompactNormal (inlineC (tf0.tfFields !! 3))

    cp2_0 = walkCpAt tf2.tfTxId 3 obs2 0
    cp0_0 = walkCpAt tf0.tfTxId 3 [] 0

    fCarry = factsD 1 (some (B hashV3)) True
    stPrev2 = walkStateD (cursorD b2 5 1 (bytes 32 0xbb)) idxV3M1 fCarry True
    stPrev0 = walkStateD (cursorD b0 5 1 (bytes 32 0xbb)) idxV3M1 fCarry True
    stOut2 = walkStateD (cursorD b2 3 1 (walkDigest cp2_0)) idxV3M1 fCarry False
    stOut0 = walkStateD (cursorD b0 3 1 (walkDigest cp0_0)) idxV3M1 fCarry True

    openNonEmptyTx = stepTx tName [] stPrev2 observeScanHash stOut2
    openEmptyTx = stepTx tName [] stPrev0 receiveGrammarHash stOut0
    openRawTx = stepTx tName rawRefs stPrev2 observeScanHash stOut2
    incompTx = stepTx tName [] (walkStateD (cursorD b2 5 1 (bytes 32 0xbb)) idxV3M1 fCarry False) observeScanHash stOut2
    badPrevTx = stepTx tName [] (walkStateD (cursorD b2 0 1 (bytes 32 0xbb)) idxV3M1 fCarry True) observeScanHash stOut2
    badNonEmptyTargetTx = stepTx tName [] stPrev2 receiveGrammarHash stOut2
    badEmptyTargetTx = stepTx tName [] stPrev0 observeScanHash stOut0
    badFactsTx = stepTx tName [] stPrev2 observeScanHash (walkStateD (cursorD b2 3 1 (walkDigest cp2_0)) idxV3M1 (factsD 0 none False) False)

-- =============================================================================
-- 6. all_purposes_observe.main
-- =============================================================================

observeParams :: CurrencySymbol -> [Data]
observeParams thread = [B receiveGrammarHash, B (symbolBytes thread), B fpPolicy]

observeCases :: [Case]
observeCases =
  [ spend params "valid: partial batch (1 of 2 observers, V3) loops to ownScript" Accept part1Tx (obsRed 0 0 opObs cp0 [wV3])
  , spend params "valid: completing 2nd observer (M1 + probe) -> receive_grammar" Accept part2Tx (obsRed 0 0 opObs cp1 [wM1])
  , spend params "valid: single batch 2 observers + tier-2 RawUtxo" Accept allRawTx (obsRed 0 0 opRaw cp0 [wV3, wM1])
  , spend params "valid: native observer leaves bitmap unchanged, sets probe_reached" Accept natObsTx (obsRed 0 0 opNat cpNat0 [wNat])
  , spend params "empty witnesses [] refused" Reject emptyWitsEchoTx (obsRed 0 0 opObs cp0 [])
  , spend params "too many witnesses (3 for 2 observers) refused" Reject allTx (obsRed 0 0 opObs cp0 [wV3, wM1, wV3])
  , spend params "walking exhausted observer cursor refused" Reject exhaustedTx (obsRed 0 0 opObs cp2 [wV3])
  , spend params "cursor with field_index /= 3 refused" Reject badFieldTx (obsRed 0 0 opObs cp0 [wV3])
  , spend params "cursor in Certifying phase refused" Reject badPhaseTx (obsRed 0 0 opObs cp0 [wV3])
  , spend params "wrong witness.source.script_hash /= observer hash refused" Reject part1Tx (obsRed 0 0 opObs cp0 [wM1])
  , spend params "wrong output hash while incomplete (receive_grammar instead of ownScript) refused" Reject badHashIncompTx (obsRed 0 0 opObs cp0 [wV3])
  , spend params "wrong output hash when complete (ownScript instead of receive_grammar) refused" Reject badHashCompTx (obsRed 0 0 opObs cp1 [wM1])
  , spend params "ShapeOnly: ExecutionArgsV1 extra trailing field" (ShapeOnly "only the five ExecutionArgsV1 fields are read; trailing field is unread") part1Tx (Constr 1 [Constr 0 [I 0, I 0, opObs, B cp0, List [wV3], I 9]])
  , spend params "ShapeOnly: ExecutionArgsV1 wrong constructor tag" (ShapeOnly "one-constructor ExecutionArgsV1 record has no arm to select; all five fields are checked as before") part1Tx (Constr 1 [Constr 1 [I 0, I 0, opObs, B cp0, List [wV3]]])
  ]
    <> continueCases "all_purposes_observe" params threadCs tName part2Tx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress receiveGrammarHash) tx) in obsRed i o opObs cp1 [wM1])
    <> cancelCases observeParams tName (some st0)
  where
    params = observeParams threadCs
    tName = BS.pack apCat4 <> bytes 28 0x06
    obsRed i o op cp ws = Constr 1 [Constr 0 [I i, I o, op, B cp, List ws]]

    obs2 = [hashV3, hashM1]
    obsNat = [hashNat]
    tf = mkTxFixture baseBody {bObservers = obs2}
    tfNat = mkTxFixture baseBody {bObservers = obsNat}
    b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False rootA
    bNat = boundV1D (acceptedSubject tfNat.tfTxId) tfNat.tfCompactNormal False rootA

    opObs = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 3))
    opRaw = bodyOpening tf.tfCompactNormal (rawC 0)
    rawRefs = [rawIn 0 (B (tf.tfFields !! 3))]
    opNat = bodyOpening tfNat.tfCompactNormal (inlineC (tfNat.tfFields !! 3))

    cp0 = walkCpAt tf.tfTxId 3 obs2 0
    cp1 = walkCpAt tf.tfTxId 3 obs2 1
    cp2 = walkCpAt tf.tfTxId 3 obs2 2
    cpNat0 = walkCpAt tfNat.tfTxId 3 obsNat 0
    cpNat1 = walkCpAt tfNat.tfTxId 3 obsNat 1

    st0 = walkStateD (cursorD b 3 1 (walkDigest cp0)) idxV3M1 (factsD 0 (some (B hashM1)) False) False
    st1 = walkStateD (cursorD b 3 1 (walkDigest cp1)) idxV3M1 (factsD 1 (some (B hashM1)) False) False
    st2 = walkStateD (cursorD b 3 1 (walkDigest cp2)) idxV3M1 (factsD 3 (some (B hashM1)) True) True

    part1Tx = stepTx tName [] st0 ownScript st1
    part2Tx = stepTx tName [] st1 receiveGrammarHash st2
    allTx = stepTx tName [] st0 receiveGrammarHash st2
    allRawTx = stepTx tName rawRefs st0 receiveGrammarHash st2

    stNat0 = walkStateD (cursorD bNat 3 1 (walkDigest cpNat0)) idxNatV3 (factsD 0 (some (B hashNat)) False) False
    stNat1 = walkStateD (cursorD bNat 3 1 (walkDigest cpNat1)) idxNatV3 (factsD 0 (some (B hashNat)) True) True
    natObsTx = stepTx tName [] stNat0 receiveGrammarHash stNat1

    exhaustedTx = stepTx tName [] st2 receiveGrammarHash st2
    emptyWitsEchoTx = stepTx tName [] st0 ownScript st0
    badFieldTx = stepTx tName [] (walkStateD (cursorD b 5 1 (walkDigest cp0)) idxV3M1 (factsD 0 (some (B hashM1)) False) False) ownScript st1
    badPhaseTx = stepTx tName [] (walkStateD (cursorD b 3 0 (walkDigest cp0)) idxV3M1 (factsD 0 (some (B hashM1)) False) False) ownScript st1
    badHashIncompTx = stepTx tName [] st0 receiveGrammarHash st1
    badHashCompTx = stepTx tName [] st1 ownScript st2

-- =============================================================================
-- 7. all_purposes_receive_grammar.main
-- =============================================================================

receiveGrammarParams :: CurrencySymbol -> [Data]
receiveGrammarParams thread = [B receiveScanHash, B nextHash, B (symbolBytes thread), B fpPolicy]

receiveGrammarCases :: [Case]
receiveGrammarCases =
  [ spend params "valid Open: exhausted field 3 -> field 2 Certifying (non-empty)" Accept openNonEmptyTx (openRed 0 0 opO2)
  , spend params "valid Open: exhausted field 3 -> field 2 Certifying (empty)" Accept openEmptyTx (openRed 0 0 opO0)
  , spend params "valid Open: tier-3 chunked (>15,148 B) outputs field" Accept openChunkTx (openRed 0 0 opChunk)
  , spend params "valid Certify: partial batch (1 of 2) loops to ownScript" Accept certPartTx (certRed 0 0 opO2 gcO2_0 1)
  , spend params "valid Certify: completes non-empty field 2 -> receive_scan" Accept certDoneNonEmptyTx (certRed 0 0 opO2 gcO2_1 1)
  , spend params "valid Certify: completes empty field 2 -> next_script_hash" Accept certDoneEmptyTx (certRed 0 0 opO0 gcO0_0 1)
  , spend params "valid Certify: tier-3 chunked (>15,148 B) outputs field completion" Accept certChunkTx (certRed 0 0 opChunk gcChunk0 1)
  , spend params "Open: incomplete field 3 refused" Reject openIncompTx (openRed 0 0 opO2)
  , spend params "Open: wrong previous_field (5 /= 3) refused" Reject openBadPrevTx (openRed 0 0 opO2)
  , spend params "Open: wrong target hash (receive_scan instead of ownScript) refused" Reject openBadTargetTx (openRed 0 0 opO2)
  , spend params "Certify: budget = 0 refused" Reject certBudget0EchoTx (certRed 0 0 opO2 gcO2_0 0)
  , spend params "Certify: negative budget refused" Reject certPartTx (certRed 0 0 opO2 gcO2_0 (-1))
  , spend params "Certify: wrong field_index (5 /= 2) refused" Reject certBadFieldTx (certRed 0 0 opO2 gcO2_0 1)
  , spend params "Certify: Walking phase refused" Reject certBadPhaseTx (certRed 0 0 opO2 gcO2_0 1)
  , spend params "Certify: substituted checkpoint bytes refused" Reject certPartTx (certRed 0 0 opO2 "\x00" 1)
  , spend params "Certify: wrong target hash (nextHash on non-empty) refused" Reject certBadNonEmptyTargetTx (certRed 0 0 opO2 gcO2_1 1)
  , spend params "Certify: wrong target hash (receive_scan on empty) refused" Reject certBadEmptyTargetTx (certRed 0 0 opO0 gcO0_0 1)
  , spend params "ShapeOnly: Open arm extra trailing field" (ShapeOnly "only input_index, output_index and opening are read on Open; trailing field is unread") openNonEmptyTx (Constr 1 [Constr 0 [I 0, I 0, opO2, I 9]])
  , spend params "ShapeOnly: Certify arm extra trailing field" (ShapeOnly "only input_index, output_index, opening, checkpoint_bytes and budget are read on Certify; trailing field is unread") certPartTx (Constr 1 [Constr 1 [I 0, I 0, opO2, B gcO2_0, I 1, I 9]])
  ]
    <> continueCases "all_purposes_receive_grammar" params threadCs tName certDoneNonEmptyTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress receiveScanHash) tx) in certRed i o opO2 gcO2_1 1)
    <> cancelCases receiveGrammarParams tName (some stPrev2Done)
  where
    params = receiveGrammarParams threadCs
    tName = BS.pack apCat4 <> bytes 28 0x07
    openRed i o op = Constr 1 [Constr 0 [I i, I o, op]]
    certRed i o op cp bgt = Constr 1 [Constr 1 [I i, I o, op, B cp, I bgt]]

    o2Items = [outputItem True True 0 hashV3, outputItem False True 0 hashM1]
    oChunkItems = [chunkedOutputItem hashV3]
    tf2 = mkTxFixture baseBody {bOutputs = o2Items}
    tf0 = mkTxFixture baseBody {bOutputs = []}
    tfChunk = mkTxFixture baseBody {bOutputs = oChunkItems}

    b2 = boundV1D (acceptedSubject tf2.tfTxId) tf2.tfCompactNormal False rootA
    b0 = boundV1D (acceptedSubject tf0.tfTxId) tf0.tfCompactNormal False rootA
    bChunk = boundV1D (acceptedSubject tfChunk.tfTxId) tfChunk.tfCompactNormal False rootA

    opO2 = bodyOpening tf2.tfCompactNormal (inlineC (tf2.tfFields !! 2))
    opO0 = bodyOpening tf0.tfCompactNormal (inlineC (tf0.tfFields !! 2))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 2
    opChunk = bodyOpening tfChunk.tfCompactNormal chunkCarriage

    gcO2_0 = grammarCpAt tf2.tfTxId 2 o2Items 0
    gcO2_1 = grammarCpAt tf2.tfTxId 2 o2Items 1
    wcO2_0 = walkCpAt tf2.tfTxId 2 o2Items 0
    gcO0_0 = grammarCpAt tf0.tfTxId 2 [] 0
    wcO0_0 = walkCpAt tf0.tfTxId 2 [] 0
    gcChunk0 = grammarCpAt tfChunk.tfTxId 2 oChunkItems 0
    wcChunk0 = walkCpAt tfChunk.tfTxId 2 oChunkItems 0

    fCarry = factsD 2 (some (B hashV3)) False
    stPrev2Done = walkStateD (cursorD b2 3 1 (bytes 32 0xcc)) idxV3M1 fCarry True
    stPrev0Done = walkStateD (cursorD b0 3 1 (bytes 32 0xcc)) idxV3M1 fCarry True
    stPrevChunkDone = walkStateD (cursorD bChunk 3 1 (bytes 32 0xcc)) idxV3M1 fCarry True

    stCertO2_0 = walkStateD (cursorD b2 2 0 (grammarDigest gcO2_0)) idxV3M1 fCarry False
    stCertO2_1 = walkStateD (cursorD b2 2 0 (grammarDigest gcO2_1)) idxV3M1 fCarry False
    stWalkO2_0 = walkStateD (cursorD b2 2 1 (walkDigest wcO2_0)) idxV3M1 fCarry False

    stCertO0_0 = walkStateD (cursorD b0 2 0 (grammarDigest gcO0_0)) idxV3M1 fCarry False
    stWalkO0_0 = walkStateD (cursorD b0 2 1 (walkDigest wcO0_0)) idxV3M1 fCarry True

    stCertChunk0 = walkStateD (cursorD bChunk 2 0 (grammarDigest gcChunk0)) idxV3M1 fCarry False
    stWalkChunk0 = walkStateD (cursorD bChunk 2 1 (walkDigest wcChunk0)) idxV3M1 fCarry False

    openNonEmptyTx = stepTx tName [] stPrev2Done ownScript stCertO2_0
    openEmptyTx = stepTx tName [] stPrev0Done ownScript stCertO0_0
    openChunkTx = stepTx tName chunkRefs stPrevChunkDone ownScript stCertChunk0
    certPartTx = stepTx tName [] stCertO2_0 ownScript stCertO2_1
    certBudget0EchoTx = stepTx tName [] stCertO2_0 ownScript stCertO2_0
    certDoneNonEmptyTx = stepTx tName [] stCertO2_1 receiveScanHash stWalkO2_0
    certDoneEmptyTx = stepTx tName [] stCertO0_0 nextHash stWalkO0_0
    certChunkTx = stepTx tName chunkRefs stCertChunk0 receiveScanHash stWalkChunk0

    openIncompTx = stepTx tName [] (walkStateD (cursorD b2 3 1 (bytes 32 0xcc)) idxV3M1 fCarry False) ownScript stCertO2_0
    openBadPrevTx = stepTx tName [] (walkStateD (cursorD b2 5 1 (bytes 32 0xcc)) idxV3M1 fCarry True) ownScript stCertO2_0
    openBadTargetTx = stepTx tName [] stPrev2Done receiveScanHash stCertO2_0
    certBadFieldTx = stepTx tName [] (walkStateD (cursorD b2 5 0 (grammarDigest gcO2_0)) idxV3M1 fCarry False) ownScript stCertO2_1
    certBadPhaseTx = stepTx tName [] (walkStateD (cursorD b2 2 1 (grammarDigest gcO2_0)) idxV3M1 fCarry False) ownScript stCertO2_1
    certBadNonEmptyTargetTx = stepTx tName [] stCertO2_1 nextHash stWalkO2_0
    certBadEmptyTargetTx = stepTx tName [] stCertO0_0 receiveScanHash stWalkO0_0

-- =============================================================================
-- 8. all_purposes_receive.main
-- =============================================================================

receiveParams :: CurrencySymbol -> [Data]
receiveParams thread = [B nextHash, B (symbolBytes thread), B fpPolicy]

receiveCases :: [Case]
receiveCases =
  [ spend params "valid: partial batch protected enterprise script (0x78, V3) loops to ownScript" Accept part1Tx (recRed 0 0 opMix cpMix0 [some wV3])
  , spend params "valid: completing unprotected script (0x70) + protected base script (0x18, >61B, M1, map 0xa4) -> nextHash" Accept part2Tx (recRed 0 0 opMix cpMix1 [none, some wM1])
  , spend params "valid: non-receive outputs (protected pubkey 0x68, protected base pubkey+script-stake 0x28, unprotected base script 0x10)" Accept nonRecTx (recRed 0 0 opNonRec cpNonRec0 [none, none, none])
  , spend params "valid: map tag 0xa3 protected base script (0x38, native + probe)" Accept mapA3NatTx (recRed 0 0 opA3 cpA3_0 [some wNat])
  , spend params "valid: tier-2 RawUtxo carriage" Accept rawAllTx (recRed 0 0 opRaw cpMix0 [some wV3, none, some wM1])
  , -- Pinned PORT-STATE.md:880-882 (`purpose.ak:184`) clamped-slice parity tests:
    spend params "purpose.ak:184 pinned: clamped 29B enterprise slice (declared len 40 > 29) accepted" Accept clamp29Tx (recRed 0 0 opClamp29 cpClamp29_0 [some wV3Only])
  , spend params "purpose.ak:184 pinned: clamped 57B base slice (declared len 64 > 57) accepted" Accept clamp57Tx (recRed 0 0 opClamp57 cpClamp57_0 [some wV3Only])
  , spend params "purpose.ak:184 pinned: short declared len 28 < 29 rejected" Reject short28Tx (recRed 0 0 opShort28 cpShort28_0 [some wV3Only])
  , spend params "protected script output with witness = None refused" Reject part1Tx (recRed 0 0 opMix cpMix0 [none])
  , spend params "unprotected script output (0x70) with witness = Some refused" Reject unprotSomeTx (recRed 0 0 opMix cpMix1 [some wM1])
  , spend params "protected pubkey output (0x68) with witness = Some refused" Reject nonRecTx (recRed 0 0 opNonRec cpNonRec0 [some wV3, none, none])
  , spend params "empty witnesses [] refused" Reject emptyWitsEchoTx (recRed 0 0 opMix cpMix0 [])
  , spend params "too many witnesses refused" Reject allTx (recRed 0 0 opMix cpMix0 [some wV3, none, some wM1, none])
  , spend params "walking exhausted outputs cursor refused" Reject exhaustedTx (recRed 0 0 opMix cpMix3 [none])
  , spend params "cursor with field_index /= 2 refused" Reject badFieldTx (recRed 0 0 opMix cpMix0 [some wV3])
  , spend params "cursor in Certifying phase refused" Reject badPhaseTx (recRed 0 0 opMix cpMix0 [some wV3])
  , spend params "wrong witness.source.script_hash /= output script credential refused" Reject part1Tx (recRed 0 0 opMix cpMix0 [some wM1])
  , spend params "malformed output prefix: map tag 0xa1 (< 162) refused" Reject badTagLowTx (recRed 0 0 opBadTagLow cpBadTagLow0 [some wV3Only])
  , spend params "malformed output prefix: map tag 0xa5 (> 164) refused" Reject badTagHighTx (recRed 0 0 opBadTagHigh cpBadTagHigh0 [some wV3Only])
  , spend params "malformed output prefix: key 0x01 (/= 0x00) refused" Reject badKeyTx (recRed 0 0 opBadKey cpBadKey0 [some wV3Only])
  , spend params "malformed output prefix: non-0x58 bytes head (0x59) refused" Reject badHeadTx (recRed 0 0 opBadHead cpBadHead0 [some wV3Only])
  , spend params "malformed output prefix: invalid 29B address header (0x48) refused" Reject badAddrHdrTx (recRed 0 0 opBadAddrHdr cpBadAddrHdr0 [some wV3Only])
  , spend params "wrong output hash while incomplete (nextHash instead of ownScript) refused" Reject badHashIncompTx (recRed 0 0 opMix cpMix0 [some wV3])
  , spend params "wrong output hash when complete (ownScript instead of nextHash) refused" Reject badHashCompTx (recRed 0 0 opMix cpMix1 [none, some wM1])
  , spend params "ShapeOnly: ReceiveArgsV1 extra trailing field" (ShapeOnly "only the five ReceiveArgsV1 fields are read; trailing field is unread") part1Tx (Constr 1 [Constr 0 [I 0, I 0, opMix, B cpMix0, List [some wV3], I 9]])
  , spend params "ShapeOnly: ReceiveArgsV1 wrong constructor tag" (ShapeOnly "one-constructor ReceiveArgsV1 record has no arm to select; all five fields are checked as before") part1Tx (Constr 1 [Constr 1 [I 0, I 0, opMix, B cpMix0, List [some wV3]]])
  ]
    <> continueCases "all_purposes_receive" params threadCs tName part2Tx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress nextHash) tx) in recRed i o opMix cpMix1 [none, some wM1])
    <> cancelCases receiveParams tName (some stMix0)
  where
    params = receiveParams threadCs
    tName = BS.pack apCat4 <> bytes 28 0x08
    recRed i o op cp ws = Constr 1 [Constr 0 [I i, I o, op, B cp, List ws]]

    outProtEntV3 = outputItem True True 0 hashV3
    outUnprotEnt = outputItem False True 0 hashM1
    outProtBaseM1Long = outputWith 0xa4 ("\x18" <> hashM1 <> hashStake) (stdOutputTrailing <> "\x02\x45hello\x03\x45world" <> bs 20 0x00)
    mixItems = [outProtEntV3, outUnprotEnt, outProtBaseM1Long]

    outProtKey = outputItem True False 0 hashKey
    outProtBaseKeyScriptStake = outputWith 0xa2 ("\x28" <> hashKey <> hashStake) stdOutputTrailing
    outUnprotBaseScript = outputWith 0xa2 ("\x10" <> hashV3 <> hashStake) stdOutputTrailing
    nonRecItems = [outProtKey, outProtBaseKeyScriptStake, outUnprotBaseScript]

    outA3Nat = outputWith 0xa3 ("\x38" <> hashNat <> hashStake) (stdOutputTrailing <> "\x02\x41\x01")

    -- Pinned PORT-STATE.md:880-882 (`purpose.ak:184`) clamped-slice items:
    itemClamp29 = "\xa2\x00\x58\x28\x78" <> hashV3
    itemClamp57 = "\xa3\x00\x58\x40\x18" <> hashV3 <> hashStake
    itemShort28 = "\xa2\x00\x58\x1c\x78" <> hashV3

    itemBadTagLow = outputWith 0xa1 ("\x78" <> hashV3) stdOutputTrailing
    itemBadTagHigh = outputWith 0xa5 ("\x78" <> hashV3) stdOutputTrailing
    itemBadKey = "\xa2\x01\x58\x1d\x78" <> hashV3 <> stdOutputTrailing
    itemBadHead = "\xa2\x00\x59\x00\x1d\x78" <> hashV3 <> stdOutputTrailing
    itemBadAddrHdr = outputWith 0xa2 ("\x48" <> hashV3) stdOutputTrailing

    mkSingle item idx f0 f1 =
      let tf = mkTxFixture baseBody {bOutputs = [item]}
          b = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False rootA
          op = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 2))
          cp0 = walkCpAt tf.tfTxId 2 [item] 0
          cp1 = walkCpAt tf.tfTxId 2 [item] 1
          s0 = walkStateD (cursorD b 2 1 (walkDigest cp0)) idx f0 False
          s1 = walkStateD (cursorD b 2 1 (walkDigest cp1)) idx f1 True
       in (op, cp0, stepTx tName [] s0 nextHash s1)

    tfMix = mkTxFixture baseBody {bOutputs = mixItems}
    bMix = boundV1D (acceptedSubject tfMix.tfTxId) tfMix.tfCompactNormal False rootA
    opMix = bodyOpening tfMix.tfCompactNormal (inlineC (tfMix.tfFields !! 2))
    opRaw = bodyOpening tfMix.tfCompactNormal (rawC 0)
    rawRefs = [rawIn 0 (B (tfMix.tfFields !! 2))]
    cpMix0 = walkCpAt tfMix.tfTxId 2 mixItems 0
    cpMix1 = walkCpAt tfMix.tfTxId 2 mixItems 1
    cpMix2 = walkCpAt tfMix.tfTxId 2 mixItems 2
    cpMix3 = walkCpAt tfMix.tfTxId 2 mixItems 3

    stMix0 = walkStateD (cursorD bMix 2 1 (walkDigest cpMix0)) idxV3M1 (factsD 0 (some (B hashM1)) False) False
    stMix1 = walkStateD (cursorD bMix 2 1 (walkDigest cpMix1)) idxV3M1 (factsD 1 (some (B hashM1)) False) False
    stMix2Bad = walkStateD (cursorD bMix 2 1 (walkDigest cpMix2)) idxV3M1 (factsD 3 (some (B hashM1)) True) False
    stMix3 = walkStateD (cursorD bMix 2 1 (walkDigest cpMix3)) idxV3M1 (factsD 3 (some (B hashM1)) True) True

    part1Tx = stepTx tName [] stMix0 ownScript stMix1
    part2Tx = stepTx tName [] stMix1 nextHash stMix3
    allTx = stepTx tName [] stMix0 nextHash stMix3
    rawAllTx = stepTx tName rawRefs stMix0 nextHash stMix3
    unprotSomeTx = stepTx tName [] stMix1 ownScript stMix2Bad
    exhaustedTx = stepTx tName [] stMix3 nextHash stMix3
    emptyWitsEchoTx = stepTx tName [] stMix0 ownScript stMix0
    badFieldTx = stepTx tName [] (walkStateD (cursorD bMix 5 1 (walkDigest cpMix0)) idxV3M1 (factsD 0 (some (B hashM1)) False) False) ownScript stMix1
    badPhaseTx = stepTx tName [] (walkStateD (cursorD bMix 2 0 (walkDigest cpMix0)) idxV3M1 (factsD 0 (some (B hashM1)) False) False) ownScript stMix1
    badHashIncompTx = stepTx tName [] stMix0 nextHash stMix1
    badHashCompTx = stepTx tName [] stMix1 ownScript stMix3

    tfNonRec = mkTxFixture baseBody {bOutputs = nonRecItems}
    bNonRec = boundV1D (acceptedSubject tfNonRec.tfTxId) tfNonRec.tfCompactNormal False rootA
    opNonRec = bodyOpening tfNonRec.tfCompactNormal (inlineC (tfNonRec.tfFields !! 2))
    cpNonRec0 = walkCpAt tfNonRec.tfTxId 2 nonRecItems 0
    cpNonRec3 = walkCpAt tfNonRec.tfTxId 2 nonRecItems 3
    nonRecTx =
      stepTx
        tName
        []
        (walkStateD (cursorD bNonRec 2 1 (walkDigest cpNonRec0)) idxV3M1 (factsD 0 (some (B hashV3)) False) False)
        nextHash
        (walkStateD (cursorD bNonRec 2 1 (walkDigest cpNonRec3)) idxV3M1 (factsD 0 (some (B hashV3)) False) True)

    (opA3, cpA3_0, mapA3NatTx) = mkSingle outA3Nat idxNatV3 (factsD 0 (some (B hashNat)) False) (factsD 0 (some (B hashNat)) True)
    (opClamp29, cpClamp29_0, clamp29Tx) = mkSingle itemClamp29 idxV3Only (factsD 0 none False) (factsD 1 none False)
    (opClamp57, cpClamp57_0, clamp57Tx) = mkSingle itemClamp57 idxV3Only (factsD 0 none False) (factsD 1 none False)
    (opShort28, cpShort28_0, short28Tx) = mkSingle itemShort28 idxV3Only (factsD 0 none False) (factsD 1 none False)
    (opBadTagLow, cpBadTagLow0, badTagLowTx) = mkSingle itemBadTagLow idxV3Only (factsD 0 none False) (factsD 1 none False)
    (opBadTagHigh, cpBadTagHigh0, badTagHighTx) = mkSingle itemBadTagHigh idxV3Only (factsD 0 none False) (factsD 1 none False)
    (opBadKey, cpBadKey0, badKeyTx) = mkSingle itemBadKey idxV3Only (factsD 0 none False) (factsD 1 none False)
    (opBadHead, cpBadHead0, badHeadTx) = mkSingle itemBadHead idxV3Only (factsD 0 none False) (factsD 1 none False)
    (opBadAddrHdr, cpBadAddrHdr0, badAddrHdrTx) = mkSingle itemBadAddrHdr idxV3Only (factsD 0 none False) (factsD 1 none False)
