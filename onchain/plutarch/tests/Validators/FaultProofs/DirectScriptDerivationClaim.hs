{-# LANGUAGE DuplicateRecordFields #-}

{- | Differential tests for all twelve claim-side
@direct_script_derivation/*.main@ validators (P065 + P066) against the Aiken
build:

* @claim_start.main@
* @claim_spend_start.main@
* @claim_spend_scan.main@
* @claim_mint_grammar.main@
* @claim_mint_scan.main@
* @claim_receive_grammar.main@
* @claim_receive_outputs.main@
* @claim_receive_finish.main@
* @claim_receive_declaration.main@
* @claimed_redeemer_grammar.main@
* @claimed_redeemer_scan.main@
* @claim_adjudicate.main@
-}
module Validators.FaultProofs.DirectScriptDerivationClaim (tests) where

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
import Midgard.Env (Env (..), preprodTesting)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Expect (..), Ledger, differentialPort)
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

claimCat4 :: [Word8]
claimCat4 = [0, 0, 0, 0x41]

adjHash, spendStartHash, spendScanHash, mintGramHash, mintScanHash, recGramHash, recOutHash, recFinHash, recDeclHash, claimedGramHash, claimedScanHash, termHash :: ByteString
adjHash = hash28 0x81
spendStartHash = hash28 0x82
spendScanHash = hash28 0x83
mintGramHash = hash28 0x84
mintScanHash = hash28 0x85
recGramHash = hash28 0x86
recOutHash = hash28 0x87
recFinHash = hash28 0x88
recDeclHash = hash28 0x89
claimedGramHash = hash28 0x8a
claimedScanHash = hash28 0x8b
termHash = hash28 0x8c

hashA, hashB, hashKey :: ByteString
hashA = bytes 28 0x22
hashB = bytes 28 0x33
hashKey = bytes 28 0x44

txIdLow, txIdHigh, rootA, preRootA :: ByteString
txIdLow = bytes 32 0x11
txIdHigh = bytes 32 0x33
rootA = bytes 32 0x44
preRootA = bytes 32 0xaa

phasPurposeL, chunkPurposeL :: ScriptPurpose
phasPurposeL = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash)))
chunkPurposeL = Rewarding (ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash)))

phasCred, chunkCred :: Credential
phasCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.phasValidatorHash))
chunkCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))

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

mintPolicyItem :: ByteString -> ByteString
mintPolicyItem pol = "\x82\x58\x1c" <> pol <> "\xa1\x41\x61\x01"

chunkedMintPolicyItem :: ByteString -> ByteString
chunkedMintPolicyItem pol =
  let entries = mconcat [cborBytes ("a" <> be 2 i) <> "\x01" | i <- [0 .. 3199 :: Integer]]
   in "\x82\x58\x1c" <> pol <> "\xb9" <> be 2 3200 <> entries

chunkedOutputItem :: ByteString -> ByteString
chunkedOutputItem payHash =
  "\xa3\x00\x58\x1d\x78" <> payHash <> "\x01\x82\x1a\x00\x1e\x84\x80\xa0\x02\x59" <> be 2 15_500 <> bs 15_500 0xcd

redeemerItem :: Integer -> Integer -> ByteString
redeemerItem tag idx = "\x84" <> cborUint tag <> cborUint idx <> "\x41\x00\x82\x01\x02"

longRedeemerItem :: Integer -> Integer -> ByteString
longRedeemerItem tag idx = "\x84" <> cborUint tag <> cborUint idx <> "\x58\x1e" <> bs 30 0xab <> "\x82\x01\x02"

chunkedRedeemerItem :: Integer -> Integer -> ByteString
chunkedRedeemerItem tag idx = "\x84" <> cborUint tag <> cborUint idx <> "\x59" <> be 2 16_000 <> bs 16_000 0x42 <> "\x82\x01\x02"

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

nibbleAt :: ByteString -> Int -> Word8
nibbleAt b idx =
  let byte = BS.index b (idx `div` 2)
   in if even idx then byte `shiftR` 4 else byte .&. 0x0f

-- | Independent MPF 2-leaf root & proofs for distinct keys.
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

-- | Independent MPF non-membership proof for @kMissing@ in a 1-leaf tree @(kPresent, vPresent)@.
nonMemberOfSingleLeaf :: (ByteString, ByteString) -> ByteString -> Data
nonMemberOfSingleLeaf (kPresent, vPresent) kMissing =
  let pPres = blake kPresent
      pMiss = blake kMissing
      common = length (takeWhile id [nibbleAt pPres i == nibbleAt pMiss i | i <- [0 .. 63]])
   in List [Constr 2 [I (toInteger common), B pPres, B (blake vPresent)]]

-- Wire constructors matching Aiken types --------------------------------------

boundV1D :: Data -> ByteString -> Bool -> ByteString -> Data
boundV1D subj compact netMismatch preRoot =
  Constr 0 [subj, B compact, Constr 0 [boolD netMismatch], B preRoot]

sourceIndexD :: ByteString -> Integer -> Data
sourceIndexD r n = Constr 0 [B r, I n]

boundIndexD :: Data -> Data -> Data
boundIndexD b idx = Constr 0 [b, idx]

cursorD :: Data -> Integer -> Integer -> ByteString -> Data
cursorD bound fi phaseTag cpDigest =
  Constr 0 [bound, I fi, Constr phaseTag [], B cpDigest]

coordD :: Integer -> Integer -> Data
coordD k i = Constr 0 [I k, I i]

purposeV1D :: Data -> ByteString -> ByteString -> Data
purposeV1D coord sh subj = Constr 0 [coord, B sh, B subj]

selectionV1D :: Data -> Data -> Data -> Data -> Data
selectionV1D b idx coord purpOpt = Constr 0 [b, idx, coord, purpOpt]

sourceV1D :: Integer -> ByteString -> Data
sourceV1D lang sh = Constr 0 [I 6, I 0, B "\x00", I lang, B sh, I 8, B rootA]

sourceSelectionV1D :: Data -> Data -> Data
sourceSelectionV1D sel srcOpt = Constr 0 [sel, srcOpt]

decisionStateV1D :: Data -> Bool -> Data
decisionStateV1D auth missing = Constr 0 [auth, boolD missing]

leafTargetD :: Data
leafTargetD = Constr 0 []

ptrTargetD :: Integer -> Data -> Data
ptrTargetD rIdx coord = Constr 1 [I rIdx, coord]

claimContextD :: Data -> Data -> Data -> Data
claimContextD bi obsOpt targ = Constr 0 [bi, obsOpt, targ]

factNotRequiredD :: Data
factNotRequiredD = Constr 0 []

factImpossibleD :: Data -> Data
factImpossibleD coord = Constr 1 [coord]

factExistingD :: Data -> Data
factExistingD purp = Constr 2 [purp]

claimPurposeStateD :: Data -> Data -> Data
claimPurposeStateD ctx fact = Constr 0 [ctx, fact]

predNotRequiredD :: Data
predNotRequiredD = Constr 0 []

predImpossibleD :: Data -> Data
predImpossibleD coord = Constr 1 [coord]

predSourceAbsentD :: Data -> Data
predSourceAbsentD auth = Constr 2 [auth]

predNativeSourceD :: Data -> Data
predNativeSourceD auth = Constr 3 [auth]

predSourcePresentD :: Data -> Data
predSourcePresentD auth = Constr 4 [auth]

predRedeemerPresentD :: Data -> Data
predRedeemerPresentD dec = Constr 5 [dec]

predRedeemerAbsentD :: Data -> Data
predRedeemerAbsentD dec = Constr 6 [dec]

finalStateD :: Data -> Data -> Data
finalStateD ctx claim = Constr 0 [ctx, claim]

spendCredD :: Data -> ByteString -> Data
spendCredD shOpt subj = Constr 0 [shOpt, B subj]

claimSpendStateD :: Data -> Data -> Data -> Integer -> Data -> Integer -> Bool -> Data
claimSpendStateD ctx idx cur rawIdx target rank complete =
  Constr 0 [ctx, idx, cur, I rawIdx, target, I rank, boolD complete]

mintScanStateD :: Data -> Integer -> ByteString -> Data -> Bool -> Data
mintScanStateD cur targetOrd prevPol selOpt complete =
  Constr 0 [cur, I targetOrd, B prevPol, selOpt, boolD complete]

mintStateD :: Data -> Data -> Data
mintStateD idx scan = Constr 0 [idx, scan]

claimMintStateD :: Data -> Data -> Data
claimMintStateD ctx work = Constr 0 [ctx, work]

outputStateD :: Data -> Data -> ByteString -> Integer -> Bool -> Data
outputStateD cur idx root cnt complete =
  Constr 0 [cur, idx, B root, I cnt, boolD complete]

claimReceiveOutStateD :: Data -> Integer -> Data -> Data
claimReceiveOutStateD ctx targetOrd scan = Constr 0 [ctx, I targetOrd, scan]

declStateD :: Data -> Data -> ByteString -> Integer -> ByteString -> Integer -> ByteString -> Data -> Data -> Data
declStateD b idx outRoot expCnt dRoot dCnt prevCred targOpt selOpt =
  Constr 0 [b, idx, B outRoot, I expCnt, B dRoot, I dCnt, B prevCred, targOpt, selOpt]

claimReceiveDeclStateD :: Data -> Data -> Data
claimReceiveDeclStateD ctx scan = Constr 0 [ctx, scan]

declaredCredD :: ByteString -> Integer -> Data -> Data
declaredCredD sh firstIdx prf = Constr 0 [B sh, I firstIdx, prf]

receivePurposeD :: Data -> Integer -> Data
receivePurposeD purp firstIdx = Constr 0 [purp, I firstIdx]

noCredW :: Data
noCredW = Constr 0 []

firstCredW :: Data -> Data
firstCredW prf = Constr 1 [prf]

repCredW :: Integer -> Data -> Data
repCredW firstIdx prf = Constr 2 [I firstIdx, prf]

pointerStateD :: Data -> Data -> Bool -> Bool -> Data
pointerStateD cur coord found complete = Constr 0 [cur, coord, boolD found, boolD complete]

scanStateD :: Data -> Data -> Data
scanStateD auth ptrState = Constr 0 [auth, ptrState]

claimedRedeemerScanD :: Data -> Data -> Data
claimedRedeemerScanD ctx scan = Constr 0 [ctx, scan]

reasonSrcMissing :: Integer -> Integer -> Data
reasonSrcMissing k i = Constr 31 [I k, I i]

reasonRedMissing :: Integer -> Integer -> Data
reasonRedMissing k i = Constr 32 [I k, I i]

reasonUnusedRed :: Integer -> Data
reasonUnusedRed i = Constr 34 [I i]

stepTx :: ByteString -> [TxInInfo] -> Data -> ByteString -> Data -> Tx
stepTx tName refs inState outHash outState =
  emptyTx
    { inputs = [threadIn tName (stepDatum (some inState))]
    , referenceInputs = refs
    , outputs = [nextOut outHash tName (stepDatum (some outState))]
    , signatories = [prover]
    }

idxSample :: Data
idxSample = sourceIndexD (bytes 32 0x77) 3

-- =============================================================================
-- Top-level suite

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "direct_script_derivation claim (P065 + P066)"
    [ claimStartTests ledger
    , claimSpendStartTests ledger
    , claimSpendScanTests ledger
    , claimMintGrammarTests ledger
    , claimMintScanTests ledger
    , claimReceiveGrammarTests ledger
    , claimReceiveOutputsTests ledger
    , claimReceiveFinishTests ledger
    , claimReceiveDeclarationTests ledger
    , claimedRedeemerGrammarTests ledger
    , claimedRedeemerScanTests ledger
    , claimAdjudicateTests ledger
    ]

-- =============================================================================
-- 1. claim_start.main

claimStartTitle, claimStartElseTitle :: Text
claimStartTitle = "fraud_proofs/direct_script_derivation/claim_start.main.spend"
claimStartElseTitle = "fraud_proofs/direct_script_derivation/claim_start.main.else"

claimStartParams :: CurrencySymbol -> [Data]
claimStartParams thread =
  [ B adjHash
  , B spendStartHash
  , B mintGramHash
  , B recGramHash
  , B (symbolBytes thread)
  , B fpPolicy
  ]

claimStartTests :: Ledger -> TestTree
claimStartTests ledger =
  testGroup
    "claim_start"
    [ differentialPort ledger claimStartTitle cases
    , differentialPort ledger claimStartElseTitle (purposeCases params)
    ]
  where
    params = claimStartParams threadCs
    header = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
    tName = threadNameFor claimCat4 header

    spends = [inputItem txIdLow 0, inputItem txIdHigh 1]
    observers = [hashA, hashB]
    mints = [mintPolicyItem hashA, mintPolicyItem hashB]
    outs = [outputItem True True 0 hashA]
    tf = mkTxFixture baseBody {bInputs = spends, bObservers = observers, bMint = mints, bOutputs = outs}

    tfChunkMint = mkTxFixture baseBody {bMint = [chunkedMintPolicyItem hashA]}
    tfChunkRec = mkTxFixture baseBody {bOutputs = [chunkedOutputItem hashA]}

    mkBound subj = boundV1D subj tf.tfCompactForced False preRootA
    mkAccBound = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False preRootA
    mkBI subj = boundIndexD (mkBound subj) idxSample
    accBI = boundIndexD mkAccBound idxSample

    -- Subjects
    subjUnused = forcedSubject tf.tfTxId "" (Just (reasonUnusedRed 0))
    subjInvKind = forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 4 0))
    subjInvNeg = forcedSubject tf.tfTxId "" (Just (reasonRedMissing 0 (-1)))
    subjSpend0 = forcedSubject tf.tfTxId "" (Just (reasonRedMissing 0 0))
    subjSpend2 = forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 0 2))
    subjSpend5 = forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 0 5))
    subjSpend1 = forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 0 1))
    subjObs0 = forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 2 0))
    subjObs1 = forcedSubject tf.tfTxId "" (Just (reasonRedMissing 2 1))
    subjObs2 = forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 2 2))
    subjMint1 = forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 1 1))
    subjRec0 = forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 3 0))

    -- Observed decision for Spend(0, 0)
    obsSpend0Purpose = purposeV1D (coordD 0 0) hashA (inputItem txIdLow 0)
    obsSpend0Sel = selectionV1D (mkBound subjSpend0) idxSample (coordD 0 0) (some obsSpend0Purpose)
    obsSpend0Dec = decisionStateV1D (sourceSelectionV1D obsSpend0Sel none) True
    obsSpend0NoneSel = selectionV1D (mkBound subjSpend0) idxSample (coordD 0 0) none
    obsSpend0NoneDec = decisionStateV1D (sourceSelectionV1D obsSpend0NoneSel none) True
    obsSpend1Purpose = purposeV1D (coordD 0 1) hashB (inputItem txIdHigh 1)
    obsSpend1Dec = decisionStateV1D (sourceSelectionV1D (selectionV1D (mkBound subjSpend0) idxSample (coordD 0 1) (some obsSpend1Purpose)) none) True

    -- Contexts
    ctxAcc = claimContextD accBI none leafTargetD
    ctxUnused = claimContextD (mkBI subjUnused) none leafTargetD
    ctxInvKind = claimContextD (mkBI subjInvKind) none leafTargetD
    ctxInvNeg = claimContextD (mkBI subjInvNeg) none leafTargetD
    ctxPtrInv = claimContextD accBI none (ptrTargetD 0 (coordD 4 0))
    ctxPtrNeg = claimContextD accBI none (ptrTargetD 0 (coordD 1 (-1)))
    ctxObsMatch = claimContextD (mkBI subjSpend0) (some obsSpend0Dec) leafTargetD
    ctxPtrMatch = claimContextD accBI (some obsSpend0Dec) (ptrTargetD 0 (coordD 0 0))
    ctxValidNoObs = claimContextD (mkBI subjSpend0) none leafTargetD
    ctxObsNoPurpose = claimContextD (mkBI subjSpend0) (some obsSpend0NoneDec) leafTargetD
    ctxObsMismatch = claimContextD (mkBI subjSpend0) (some obsSpend1Dec) leafTargetD

    ctxSpend2 = claimContextD (mkBI subjSpend2) none leafTargetD
    ctxSpend5 = claimContextD (mkBI subjSpend5) (some obsSpend0Dec) leafTargetD
    ctxSpend1 = claimContextD (mkBI subjSpend1) none leafTargetD
    ctxPtrSpend2 = claimContextD accBI none (ptrTargetD 0 (coordD 0 2))

    ctxObs0 = claimContextD (mkBI subjObs0) none leafTargetD
    ctxObs1 = claimContextD (mkBI subjObs1) (some obsSpend0Dec) leafTargetD
    ctxObs2 = claimContextD (mkBI subjObs2) none leafTargetD
    ctxPtrObs0 = claimContextD accBI none (ptrTargetD 1 (coordD 2 0))

    ctxMint1 = claimContextD (mkBI subjMint1) (some obsSpend0Dec) leafTargetD
    ctxPtrMint0 = claimContextD accBI none (ptrTargetD 0 (coordD 1 0))

    ctxRec0 = claimContextD (mkBI subjRec0) (some obsSpend0Dec) leafTargetD
    ctxPtrRec0 = claimContextD accBI none (ptrTargetD 0 (coordD 3 0))

    -- Chunked contexts
    bChunkMint = boundV1D (forcedSubject tfChunkMint.tfTxId "" (Just (reasonSrcMissing 1 0))) tfChunkMint.tfCompactForced False preRootA
    ctxChunkMint = claimContextD (boundIndexD bChunkMint idxSample) none leafTargetD
    bChunkRec = boundV1D (forcedSubject tfChunkRec.tfTxId "" (Just (reasonSrcMissing 3 0))) tfChunkRec.tfCompactForced False preRootA
    ctxChunkRec = claimContextD (boundIndexD bChunkRec idxSample) none leafTargetD

    -- Openings (forced compact for forcedSubject, normal compact for acceptedSubject)
    opF0 = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 0))
    opF0Acc = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 0))
    opF0Raw = bodyOpening tf.tfCompactForced (rawC 0)
    rawRefF0 = rawIn 0 (B (tf.tfFields !! 0))
    opF3 = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 3))
    opF3Acc = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 3))
    opF3Raw = bodyOpening tf.tfCompactForced (rawC 0)
    rawRefF3 = rawIn 0 (B (tf.tfFields !! 3))
    opF5 = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 5))
    opF5Acc = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 5))
    opF2 = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 2))
    opF2Acc = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 2))
    (chunkMintRefs, chunkMintCarriage) = fixtureChunkedRefs tfChunkMint 5
    opF5Chunk = bodyOpening tfChunkMint.tfCompactForced chunkMintCarriage
    (chunkRecRefs, chunkRecCarriage) = fixtureChunkedRefs tfChunkRec 2
    opF2Chunk = bodyOpening tfChunkRec.tfCompactForced chunkRecCarriage

    -- Expected outputs
    mintCp0 tid items = grammarDigest (grammarCpAt tid 5 items 0)
    recCp0 tid items = grammarDigest (grammarCpAt tid 2 items 0)
    mintInitOut ctx bound tid items targOrd =
      claimMintStateD ctx (mintStateD idxSample (mintScanStateD (cursorD bound 5 0 (mintCp0 tid items)) targOrd "" none False))
    recInitOut ctx bound tid items targOrd =
      claimReceiveOutStateD ctx targOrd (outputStateD (cursorD bound 2 0 (recCp0 tid items)) idxSample emptyRoot 0 False)

    -- Redeemers
    completeRed i o = Constr 1 [Constr 0 [I i, I o]]
    spendRed i o = Constr 1 [Constr 1 [I i, I o]]
    spendOorRed i o op = Constr 1 [Constr 2 [I i, I o, op]]
    observeRed i o op = Constr 1 [Constr 3 [I i, I o, op]]
    mintRed i o op = Constr 1 [Constr 4 [I i, I o, op]]
    receiveRed i o op = Constr 1 [Constr 5 [I i, I o, op]]

    -- Base txs
    accCompleteTx = stepTx tName [] ctxAcc adjHash (claimPurposeStateD ctxAcc factNotRequiredD)
    spendStartTx = stepTx tName [] ctxSpend1 spendStartHash ctxSpend1
    spendOor2Tx = stepTx tName [] ctxSpend2 adjHash (claimPurposeStateD ctxSpend2 (factImpossibleD (coordD 0 2)))
    obs0Tx = stepTx tName [] ctxObs0 adjHash (claimPurposeStateD ctxObs0 (factExistingD (purposeV1D (coordD 2 0) hashA hashA)))
    mint1Tx = stepTx tName [] ctxMint1 mintGramHash (mintInitOut ctxMint1 (mkBound subjMint1) tf.tfTxId mints 1)
    rec0Tx = stepTx tName [] ctxRec0 recGramHash (recInitOut ctxRec0 (mkBound subjRec0) tf.tfTxId outs 0)

    cases =
      [ spend params "valid Complete: accepted leaf -> NotRequired" Accept accCompleteTx (completeRed 0 0)
      , spend params "valid Complete: non-purpose reason (UnusedRedeemer) -> NotRequired" Accept (stepTx tName [] ctxUnused adjHash (claimPurposeStateD ctxUnused factNotRequiredD)) (completeRed 0 0)
      , spend params "valid Complete: invalid kind=4 (LeafPurpose, observed=None) -> ImpossiblePurpose" Accept (stepTx tName [] ctxInvKind adjHash (claimPurposeStateD ctxInvKind (factImpossibleD (coordD 4 0)))) (completeRed 0 0)
      , spend params "valid Complete: negative index=-1 (LeafPurpose) -> ImpossiblePurpose" Accept (stepTx tName [] ctxInvNeg adjHash (claimPurposeStateD ctxInvNeg (factImpossibleD (coordD 0 (-1))))) (completeRed 0 0)
      , spend params "valid Complete: invalid kind=4 (RedeemerPointer) -> ImpossiblePurpose" Accept (stepTx tName [] ctxPtrInv adjHash (claimPurposeStateD ctxPtrInv (factImpossibleD (coordD 4 0)))) (completeRed 0 0)
      , spend params "valid Complete: negative index=-1 (RedeemerPointer) -> ImpossiblePurpose" Accept (stepTx tName [] ctxPtrNeg adjHash (claimPurposeStateD ctxPtrNeg (factImpossibleD (coordD 1 (-1))))) (completeRed 0 0)
      , spend params "valid Complete: valid coordinate matches observed (LeafPurpose) -> ExistingPurpose" Accept (stepTx tName [] ctxObsMatch adjHash (claimPurposeStateD ctxObsMatch (factExistingD obsSpend0Purpose))) (completeRed 0 0)
      , spend params "valid Complete: valid coordinate matches observed (RedeemerPointer) -> ExistingPurpose" Accept (stepTx tName [] ctxPtrMatch adjHash (claimPurposeStateD ctxPtrMatch (factExistingD obsSpend0Purpose))) (completeRed 0 0)
      , spend params "Complete: valid coordinate with observed=None refused" Reject (stepTx tName [] ctxValidNoObs adjHash (claimPurposeStateD ctxValidNoObs (factExistingD obsSpend0Purpose))) (completeRed 0 0)
      , spend params "Complete: observed has purpose=None refused" Reject (stepTx tName [] ctxObsNoPurpose adjHash (claimPurposeStateD ctxObsNoPurpose (factExistingD obsSpend0Purpose))) (completeRed 0 0)
      , spend params "Complete: observed coordinate mismatch refused" Reject (stepTx tName [] ctxObsMismatch adjHash (claimPurposeStateD ctxObsMismatch (factExistingD obsSpend1Purpose))) (completeRed 0 0)
      , spend params "Complete: wrong target hash refused" Reject (stepTx tName [] ctxAcc spendStartHash (claimPurposeStateD ctxAcc factNotRequiredD)) (completeRed 0 0)
      , spend params "valid Spend: forwards ClaimContextV1 unchanged -> spendStartHash" Accept spendStartTx (spendRed 0 0)
      , spend params "valid Spend: RedeemerPointer forwards unchanged -> spendStartHash" Accept (stepTx tName [] ctxPtrSpend2 spendStartHash ctxPtrSpend2) (spendRed 0 0)
      , spend params "Spend: wrong target hash refused" Reject (stepTx tName [] ctxSpend1 adjHash ctxSpend1) (spendRed 0 0)
      , spend params "Spend: mutated output state refused" Reject (stepTx tName [] ctxSpend1 spendStartHash ctxAcc) (spendRed 0 0)
      , spend params "valid SpendOutOfRange: idx == count (2 == 2) -> ImpossiblePurpose" Accept spendOor2Tx (spendOorRed 0 0 opF0)
      , spend params "valid SpendOutOfRange: idx > count (5 > 2, distinct from observed) -> ImpossiblePurpose" Accept (stepTx tName [] ctxSpend5 adjHash (claimPurposeStateD ctxSpend5 (factImpossibleD (coordD 0 5)))) (spendOorRed 0 0 opF0)
      , spend params "valid SpendOutOfRange: RedeemerPointer -> ImpossiblePurpose" Accept (stepTx tName [] ctxPtrSpend2 adjHash (claimPurposeStateD ctxPtrSpend2 (factImpossibleD (coordD 0 2)))) (spendOorRed 0 0 opF0Acc)
      , spend params "valid SpendOutOfRange: tier-2 raw reference carriage" Accept (stepTx tName [rawRefF0] ctxSpend2 adjHash (claimPurposeStateD ctxSpend2 (factImpossibleD (coordD 0 2)))) (spendOorRed 0 0 opF0Raw)
      , spend params "SpendOutOfRange: idx < count (1 < 2) refused" Reject (stepTx tName [] ctxSpend1 adjHash (claimPurposeStateD ctxSpend1 (factImpossibleD (coordD 0 1)))) (spendOorRed 0 0 opF0)
      , spend params "SpendOutOfRange: wrong purpose kind (Mint) refused" Reject (stepTx tName [] ctxMint1 adjHash (claimPurposeStateD ctxMint1 (factImpossibleD (coordD 1 1)))) (spendOorRed 0 0 opF0)
      , spend params "SpendOutOfRange: coordinate equals observed refused" Reject (stepTx tName [] ctxObsMatch adjHash (claimPurposeStateD ctxObsMatch (factImpossibleD (coordD 0 0)))) (spendOorRed 0 0 opF0)
      , spend params "valid Observe: in-range idx=0 -> ExistingPurpose" Accept obs0Tx (observeRed 0 0 opF3)
      , spend params "valid Observe: in-range idx=1 (distinct from observed) -> ExistingPurpose" Accept (stepTx tName [] ctxObs1 adjHash (claimPurposeStateD ctxObs1 (factExistingD (purposeV1D (coordD 2 1) hashB hashB)))) (observeRed 0 0 opF3)
      , spend params "valid Observe: out-of-range idx=2 -> ImpossiblePurpose" Accept (stepTx tName [] ctxObs2 adjHash (claimPurposeStateD ctxObs2 (factImpossibleD (coordD 2 2)))) (observeRed 0 0 opF3)
      , spend params "valid Observe: RedeemerPointer -> ExistingPurpose" Accept (stepTx tName [] ctxPtrObs0 adjHash (claimPurposeStateD ctxPtrObs0 (factExistingD (purposeV1D (coordD 2 0) hashA hashA)))) (observeRed 0 0 opF3Acc)
      , spend params "valid Observe: tier-2 raw reference carriage" Accept (stepTx tName [rawRefF3] ctxObs0 adjHash (claimPurposeStateD ctxObs0 (factExistingD (purposeV1D (coordD 2 0) hashA hashA)))) (observeRed 0 0 opF3Raw)
      , spend params "Observe: wrong purpose kind (Spend) refused" Reject (stepTx tName [] ctxSpend1 adjHash (claimPurposeStateD ctxSpend1 (factExistingD (purposeV1D (coordD 0 1) hashA hashA)))) (observeRed 0 0 opF3)
      , spend params "Observe: wrong script_hash in output refused" Reject (stepTx tName [] ctxObs0 adjHash (claimPurposeStateD ctxObs0 (factExistingD (purposeV1D (coordD 2 0) hashB hashB)))) (observeRed 0 0 opF3)
      , spend params "valid Mint: opens field 5 Certifying -> mintGramHash" Accept mint1Tx (mintRed 0 0 opF5)
      , spend params "valid Mint: RedeemerPointer -> mintGramHash" Accept (stepTx tName [] ctxPtrMint0 mintGramHash (mintInitOut ctxPtrMint0 mkAccBound tf.tfTxId mints 0)) (mintRed 0 0 opF5Acc)
      , spend params "valid Mint: tier-3 certified chunked carriage" Accept (stepTx tName chunkMintRefs ctxChunkMint mintGramHash (mintInitOut ctxChunkMint bChunkMint tfChunkMint.tfTxId [chunkedMintPolicyItem hashA] 0)) (mintRed 0 0 opF5Chunk)
      , spend params "Mint: wrong purpose kind (Observe) refused" Reject (stepTx tName [] ctxObs0 mintGramHash (mintInitOut ctxObs0 (mkBound subjObs0) tf.tfTxId mints 0)) (mintRed 0 0 opF5)
      , spend params "Mint: wrong target hash refused" Reject (stepTx tName [] ctxMint1 adjHash (mintInitOut ctxMint1 (mkBound subjMint1) tf.tfTxId mints 1)) (mintRed 0 0 opF5)
      , spend params "valid Receive: opens field 2 Certifying -> recGramHash" Accept rec0Tx (receiveRed 0 0 opF2)
      , spend params "valid Receive: RedeemerPointer -> recGramHash" Accept (stepTx tName [] ctxPtrRec0 recGramHash (recInitOut ctxPtrRec0 mkAccBound tf.tfTxId outs 0)) (receiveRed 0 0 opF2Acc)
      , spend params "valid Receive: tier-3 certified chunked carriage" Accept (stepTx tName chunkRecRefs ctxChunkRec recGramHash (recInitOut ctxChunkRec bChunkRec tfChunkRec.tfTxId [chunkedOutputItem hashA] 0)) (receiveRed 0 0 opF2Chunk)
      , spend params "Receive: wrong purpose kind (Mint) refused" Reject (stepTx tName [] ctxMint1 recGramHash (recInitOut ctxMint1 (mkBound subjMint1) tf.tfTxId outs 1)) (receiveRed 0 0 opF2)
      , spend params "Receive: wrong target hash refused" Reject (stepTx tName [] ctxRec0 adjHash (recInitOut ctxRec0 (mkBound subjRec0) tf.tfTxId outs 0)) (receiveRed 0 0 opF2)
      , spend params "unknown StartActionV1 arm 6 refused" Reject accCompleteTx (Constr 1 [Constr 6 [I 0, I 0]])
      , spend params "ShapeOnly: Complete extra trailing field" (ShapeOnly "only input_index and output_index are read on Complete") accCompleteTx (Constr 1 [Constr 0 [I 0, I 0, I 9]])
      ]
        <> continueCases "claim_start" params threadCs tName accCompleteTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress adjHash) tx) in completeRed i o)
        <> cancelCases claimStartParams tName (some ctxAcc)

-- =============================================================================
-- 2. claim_spend_start.main

claimSpendStartTitle, claimSpendStartElseTitle :: Text
claimSpendStartTitle = "fraud_proofs/direct_script_derivation/claim_spend_start.main.spend"
claimSpendStartElseTitle = "fraud_proofs/direct_script_derivation/claim_spend_start.main.else"

claimSpendStartParams :: CurrencySymbol -> [Data]
claimSpendStartParams thread = [B spendScanHash, B (symbolBytes thread), B fpPolicy]

claimSpendStartTests :: Ledger -> TestTree
claimSpendStartTests ledger =
  testGroup
    "claim_spend_start"
    [ differentialPort ledger claimSpendStartTitle cases
    , differentialPort ledger claimSpendStartElseTitle (purposeCases params)
    ]
  where
    params = claimSpendStartParams threadCs
    header = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
    tName = threadNameFor claimCat4 header

    -- Item 0: txIdHigh#1 (larger bytes, key-locked), Item 1: txIdLow#0 (smaller bytes, script-locked)
    rawHigh = inputItem txIdHigh 1
    rawLow = inputItem txIdLow 0
    spends = [rawHigh, rawLow]
    tf = mkTxFixture baseBody {bInputs = spends}

    addrScript = "\x78" <> hashA
    addrKey = "\x60" <> hashKey
    descScript = outputDescriptorForAddr 0 addrScript
    descKey = outputDescriptorForAddr 1 addrKey
    (utxoRoot, proofScript, proofKey) = twoLeafMpf (rawLow, descScript) (rawHigh, descKey)

    subj = forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 0 0))
    bound = boundV1D subj tf.tfCompactForced False utxoRoot
    ctx = claimContextD (boundIndexD bound idxSample) none leafTargetD

    opF0 = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 0))
    opF0Raw = bodyOpening tf.tfCompactForced (rawC 0)
    rawRefF0 = rawIn 0 (B (tf.tfFields !! 0))

    memScript = Constr 0 [proofScript]
    memKey = Constr 0 [proofKey]
    memChunk = Constr 1 [Constr 0 [List [I 0]]]

    cp1 = walkDigest (walkCpAt tf.tfTxId 0 spends 1)
    cp2 = walkDigest (walkCpAt tf.tfTxId 0 spends 2)

    outState rawIdx credOpt rawItem cp rank comp =
      claimSpendStateD ctx idxSample (cursorD bound 0 1 cp) rawIdx (spendCredD credOpt rawItem) rank comp

    openRed i o rawIdx op desc mem bud =
      Constr 1 [Constr 0 [I i, I o, I rawIdx, op, B desc, mem, I bud]]

    withPhas key desc prf tx =
      tx
        { withdrawals = [(phasCred, 0)]
        , redeemers = [(phasPurposeL, List [B utxoRoot, B key, B desc, prf])]
        }

    scriptFullTx = withPhas rawLow descScript proofScript (stepTx tName [] ctx spendScanHash (outState 1 (some (B hashA)) rawLow cp2 0 True))
    scriptPartialTx = withPhas rawLow descScript proofScript (stepTx tName [] ctx spendScanHash (outState 1 (some (B hashA)) rawLow cp1 0 False))
    keyFullTx = withPhas rawHigh descKey proofKey (stepTx tName [] ctx spendScanHash (outState 0 none rawHigh cp2 1 True))
    chunkTx =
      (stepTx tName [] ctx spendScanHash (outState 1 (some (B hashA)) rawLow cp2 0 True))
        { withdrawals = [(chunkCred, 0)]
        , redeemers = [(chunkPurposeL, Constr 0 [Constr 0 [], B utxoRoot, B rawLow, B (blake descScript), List [I 0]])]
        }
    rawFieldTx = withPhas rawLow descScript proofScript (stepTx tName [rawRefF0] ctx spendScanHash (outState 1 (some (B hashA)) rawLow cp2 0 True))
    noWithdTx = stepTx tName [] ctx spendScanHash (outState 1 (some (B hashA)) rawLow cp2 0 True)
    badProof = List [Constr 2 [I 0, B (bytes 32 0xee), B (bytes 32 0xff)]]

    cases =
      [ spend params "valid: script spend, full page (budget=2 -> rank=0, complete=True)" Accept scriptFullTx (openRed 0 0 1 opF0 descScript memScript 2)
      , spend params "valid: script spend, partial page (budget=1 -> rank=0, complete=False)" Accept scriptPartialTx (openRed 0 0 1 opF0 descScript memScript 1)
      , spend params "valid: key-locked spend -> target.script_hash=None, rank=1, complete=True" Accept keyFullTx (openRed 0 0 0 opF0 descKey memKey 2)
      , spend params "valid: ChunkedProof (mpfChunkedVerify withdrawal) carriage" Accept chunkTx (openRed 0 0 1 opF0 descScript memChunk 2)
      , spend params "valid: tier-2 raw field carriage" Accept rawFieldTx (openRed 0 0 1 opF0Raw descScript memScript 2)
      , spend params "missing pHas withdrawal refused" Reject noWithdTx (openRed 0 0 1 opF0 descScript memScript 2)
      , spend params "budget = 0 refused" Reject scriptFullTx (openRed 0 0 1 opF0 descScript memScript 0)
      , spend params "budget = 17 (> scan_batch 16) refused" Reject scriptFullTx (openRed 0 0 1 opF0 descScript memScript 17)
      , spend params "raw_item_index out of range (2) refused" Reject scriptFullTx (openRed 0 0 2 opF0 descScript memScript 2)
      , spend params "mismatched pHas proof refused" Reject scriptFullTx (openRed 0 0 1 opF0 descScript (Constr 0 [badProof]) 2)
      , spend params "descriptor outref mismatch refused" Reject keyFullTx (openRed 0 0 1 opF0 descKey memKey 2)
      , spend params "wrong target hash refused" Reject (withPhas rawLow descScript proofScript (stepTx tName [] ctx adjHash (outState 1 (some (B hashA)) rawLow cp2 0 True))) (openRed 0 0 1 opF0 descScript memScript 2)
      , spend params "tampered rank (1 instead of 0) refused" Reject (withPhas rawLow descScript proofScript (stepTx tName [] ctx spendScanHash (outState 1 (some (B hashA)) rawLow cp2 1 True))) (openRed 0 0 1 opF0 descScript memScript 2)
      , spend params "ShapeOnly: OpenActionV1 extra trailing field" (ShapeOnly "only the 7 OpenActionV1 fields are read") scriptFullTx (Constr 1 [Constr 0 [I 0, I 0, I 1, opF0, B descScript, memScript, I 2, I 9]])
      ]
        <> continueCases "claim_spend_start" params threadCs tName scriptFullTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress spendScanHash) tx) in openRed i o 1 opF0 descScript memScript 2)
        <> cancelCases claimSpendStartParams tName (some ctx)

-- =============================================================================
-- 3. claim_spend_scan.main

claimSpendScanTitle, claimSpendScanElseTitle :: Text
claimSpendScanTitle = "fraud_proofs/direct_script_derivation/claim_spend_scan.main.spend"
claimSpendScanElseTitle = "fraud_proofs/direct_script_derivation/claim_spend_scan.main.else"

claimSpendScanParams :: CurrencySymbol -> [Data]
claimSpendScanParams thread = [B adjHash, B (symbolBytes thread), B fpPolicy]

claimSpendScanTests :: Ledger -> TestTree
claimSpendScanTests ledger =
  testGroup
    "claim_spend_scan"
    [ differentialPort ledger claimSpendScanTitle cases
    , differentialPort ledger claimSpendScanElseTitle (purposeCases params)
    ]
  where
    params = claimSpendScanParams threadCs
    header = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
    tName = threadNameFor claimCat4 header

    rawHigh = inputItem txIdHigh 1
    rawLow = inputItem txIdLow 0
    spends = [rawHigh, rawLow]
    tf = mkTxFixture baseBody {bInputs = spends}

    subj0 = forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 0 0))
    subj1 = forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 0 1))
    subjMint = forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 1 0))
    bound0 = boundV1D subj0 tf.tfCompactForced False preRootA
    bound1 = boundV1D subj1 tf.tfCompactForced False preRootA
    boundMint = boundV1D subjMint tf.tfCompactForced False preRootA

    obs0Dec = decisionStateV1D (sourceSelectionV1D (selectionV1D bound0 idxSample (coordD 0 0) (some (purposeV1D (coordD 0 0) hashA rawLow))) none) True

    ctx0 = claimContextD (boundIndexD bound0 idxSample) none leafTargetD
    ctx1 = claimContextD (boundIndexD bound1 idxSample) none leafTargetD
    ctxPtr1 = claimContextD (boundIndexD (boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False preRootA) idxSample) none (ptrTargetD 0 (coordD 0 1))
    ctxSameObs = claimContextD (boundIndexD bound0 idxSample) (some obs0Dec) leafTargetD
    ctxMint = claimContextD (boundIndexD boundMint idxSample) none leafTargetD

    opF0 = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 0))
    opF0Raw = bodyOpening tf.tfCompactForced (rawC 0)
    rawRefF0 = rawIn 0 (B (tf.tfFields !! 0))

    cp0Bytes = walkCpAt tf.tfTxId 0 spends 0
    cp1Bytes = walkCpAt tf.tfTxId 0 spends 1
    cp2Bytes = walkCpAt tf.tfTxId 0 spends 2
    d0 = walkDigest cp0Bytes
    d1 = walkDigest cp1Bytes
    d2 = walkDigest cp2Bytes

    stScript0 = claimSpendStateD ctx0 idxSample (cursorD bound0 0 1 d0) 1 (spendCredD (some (B hashA)) rawLow) 0 False
    stScript1 = claimSpendStateD ctx0 idxSample (cursorD bound0 0 1 d1) 1 (spendCredD (some (B hashA)) rawLow) 0 False
    stScriptDone = claimSpendStateD ctx0 idxSample (cursorD bound0 0 1 d2) 1 (spendCredD (some (B hashA)) rawLow) 0 True

    stKey1 = claimSpendStateD ctx1 idxSample (cursorD bound1 0 1 d1) 0 (spendCredD none rawHigh) 0 False
    stKeyDone = claimSpendStateD ctx1 idxSample (cursorD bound1 0 1 d2) 0 (spendCredD none rawHigh) 1 True

    stPtrDone = claimSpendStateD ctxPtr1 idxSample (cursorD (boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False preRootA) 0 1 d2) 0 (spendCredD (some (B hashB)) rawHigh) 1 True

    scanRed i o op cp bud = Constr 1 [Constr 0 [Constr 0 [I i, I o, op, B cp, I bud]]]
    finishRed i o = Constr 1 [Constr 1 [I i, I o]]

    scanPage1Tx = stepTx tName [] stScript0 ownScript stScript1
    scanKeyFinalTx = stepTx tName [] stKey1 ownScript stKeyDone
    finishScriptTx = stepTx tName [] stScriptDone adjHash (claimPurposeStateD ctx0 (factExistingD (purposeV1D (coordD 0 0) hashA rawLow)))
    finishKeyTx = stepTx tName [] stKeyDone adjHash (claimPurposeStateD ctx1 (factImpossibleD (coordD 0 1)))
    finishPtrTx = stepTx tName [] stPtrDone adjHash (claimPurposeStateD ctxPtr1 (factExistingD (purposeV1D (coordD 0 1) hashB rawHigh)))

    cases =
      [ spend params "valid Scan: page 1 non-incrementing -> self" Accept scanPage1Tx (scanRed 0 0 opF0 cp0Bytes 1)
      , spend params "valid Scan: final page incrementing rank (0 -> 1, complete=True) -> self" Accept scanKeyFinalTx (scanRed 0 0 opF0 cp1Bytes 1)
      , spend params "valid Scan: tier-2 raw carriage" Accept (stepTx tName [rawRefF0] stKey1 ownScript stKeyDone) (scanRed 0 0 opF0Raw cp1Bytes 1)
      , spend params "Scan: already complete=True (echo state) refused" Reject (stepTx tName [] stScriptDone ownScript stScriptDone) (scanRed 0 0 opF0 cp2Bytes 1)
      , spend params "Scan: budget=0 (echo state) refused" Reject (stepTx tName [] stScript0 ownScript stScript0) (scanRed 0 0 opF0 cp0Bytes 0)
      , spend params "Scan: budget=17 (> 16) refused" Reject scanPage1Tx (scanRed 0 0 opF0 cp0Bytes 17)
      , spend params "Scan: wrong target hash (adjHash instead of ownHash) refused" Reject (stepTx tName [] stScript0 adjHash stScript1) (scanRed 0 0 opF0 cp0Bytes 1)
      , spend params "valid Finish: script spend -> ExistingPurpose -> adjHash" Accept finishScriptTx (finishRed 0 0)
      , spend params "valid Finish: key spend -> ImpossiblePurpose -> adjHash" Accept finishKeyTx (finishRed 0 0)
      , spend params "valid Finish: RedeemerPointer script spend -> ExistingPurpose" Accept finishPtrTx (finishRed 0 0)
      , spend params "Finish: complete=False refused" Reject (stepTx tName [] stScript1 adjHash (claimPurposeStateD ctx0 (factExistingD (purposeV1D (coordD 0 0) hashA rawLow)))) (finishRed 0 0)
      , spend params "Finish: rank != coordinate.index refused" Reject (stepTx tName [] (claimSpendStateD ctx1 idxSample (cursorD bound1 0 1 d2) 1 (spendCredD (some (B hashA)) rawLow) 0 True) adjHash (claimPurposeStateD ctx1 (factExistingD (purposeV1D (coordD 0 1) hashA rawLow)))) (finishRed 0 0)
      , spend params "Finish: cursor.phase=Certifying refused" Reject (stepTx tName [] (claimSpendStateD ctx0 idxSample (cursorD bound0 0 0 d2) 1 (spendCredD (some (B hashA)) rawLow) 0 True) adjHash (claimPurposeStateD ctx0 (factExistingD (purposeV1D (coordD 0 0) hashA rawLow)))) (finishRed 0 0)
      , spend params "Finish: cursor.field_index=1 refused" Reject (stepTx tName [] (claimSpendStateD ctx0 idxSample (cursorD bound0 1 1 d2) 1 (spendCredD (some (B hashA)) rawLow) 0 True) adjHash (claimPurposeStateD ctx0 (factExistingD (purposeV1D (coordD 0 0) hashA rawLow)))) (finishRed 0 0)
      , spend params "Finish: reopened source_index != context.bound.source_index refused" Reject (stepTx tName [] (claimSpendStateD ctx0 (sourceIndexD rootA 9) (cursorD bound0 0 1 d2) 1 (spendCredD (some (B hashA)) rawLow) 0 True) adjHash (claimPurposeStateD ctx0 (factExistingD (purposeV1D (coordD 0 0) hashA rawLow)))) (finishRed 0 0)
      , spend params "Finish: coordinate matches observed refused" Reject (stepTx tName [] (claimSpendStateD ctxSameObs idxSample (cursorD bound0 0 1 d2) 1 (spendCredD (some (B hashA)) rawLow) 0 True) adjHash (claimPurposeStateD ctxSameObs (factExistingD (purposeV1D (coordD 0 0) hashA rawLow)))) (finishRed 0 0)
      , spend params "Finish: wrong kind (Mint) refused" Reject (stepTx tName [] (claimSpendStateD ctxMint idxSample (cursorD boundMint 0 1 d2) 1 (spendCredD (some (B hashA)) rawLow) 0 True) adjHash (claimPurposeStateD ctxMint (factExistingD (purposeV1D (coordD 1 0) hashA rawLow)))) (finishRed 0 0)
      , spend params "Finish: wrong target hash (ownHash) refused" Reject (stepTx tName [] stScriptDone ownScript (claimPurposeStateD ctx0 (factExistingD (purposeV1D (coordD 0 0) hashA rawLow)))) (finishRed 0 0)
      , spend params "ShapeOnly: Finish extra trailing field" (ShapeOnly "only input_index and output_index are read on Finish") finishScriptTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
      ]
        <> continueCases "claim_spend_scan" params threadCs tName finishScriptTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress adjHash) tx) in finishRed i o)
        <> cancelCases claimSpendScanParams tName (some stScriptDone)

-- =============================================================================
-- 4. claim_mint_grammar.main

claimMintGrammarTitle, claimMintGrammarElseTitle :: Text
claimMintGrammarTitle = "fraud_proofs/direct_script_derivation/claim_mint_grammar.main.spend"
claimMintGrammarElseTitle = "fraud_proofs/direct_script_derivation/claim_mint_grammar.main.else"

claimMintGrammarParams :: CurrencySymbol -> [Data]
claimMintGrammarParams thread = [B mintScanHash, B (symbolBytes thread), B fpPolicy]

claimMintGrammarTests :: Ledger -> TestTree
claimMintGrammarTests ledger =
  testGroup
    "claim_mint_grammar"
    [ differentialPort ledger claimMintGrammarTitle cases
    , differentialPort ledger claimMintGrammarElseTitle (purposeCases params)
    ]
  where
    params = claimMintGrammarParams threadCs
    header = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
    tName = threadNameFor claimCat4 header

    mints = [mintPolicyItem hashA, mintPolicyItem hashB]
    tf = mkTxFixture baseBody {bMint = mints}
    tfEmpty = mkTxFixture baseBody {bMint = []}
    tfChunk = mkTxFixture baseBody {bMint = [chunkedMintPolicyItem hashA]}

    mkCtx t = claimContextD (boundIndexD (boundV1D (forcedSubject t.tfTxId "" (Just (reasonSrcMissing 1 0))) t.tfCompactForced False preRootA) idxSample) none leafTargetD
    bound = boundV1D (forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 1 0))) tf.tfCompactForced False preRootA
    ctx = mkCtx tf
    boundEmpty = boundV1D (forcedSubject tfEmpty.tfTxId "" (Just (reasonSrcMissing 1 0))) tfEmpty.tfCompactForced False preRootA
    ctxEmpty = mkCtx tfEmpty
    boundChunk = boundV1D (forcedSubject tfChunk.tfTxId "" (Just (reasonSrcMissing 1 0))) tfChunk.tfCompactForced False preRootA
    ctxChunk = mkCtx tfChunk

    opF5 = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 5))
    opF5Empty = bodyOpening tfEmpty.tfCompactForced (inlineC (tfEmpty.tfFields !! 5))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 5
    opF5Chunk = bodyOpening tfChunk.tfCompactForced chunkCarriage

    g0Bytes = grammarCpAt tf.tfTxId 5 mints 0
    g1Bytes = grammarCpAt tf.tfTxId 5 mints 1
    w0Bytes = walkCpAt tf.tfTxId 5 mints 0
    gEmptyBytes = grammarCpAt tfEmpty.tfTxId 5 [] 0
    wEmptyBytes = walkCpAt tfEmpty.tfTxId 5 [] 0
    gChunkBytes = grammarCpAt tfChunk.tfTxId 5 [chunkedMintPolicyItem hashA] 0
    wChunkBytes = walkCpAt tfChunk.tfTxId 5 [chunkedMintPolicyItem hashA] 0

    mkSt c b fi ph cp prev sel comp = claimMintStateD c (mintStateD idxSample (mintScanStateD (cursorD b fi ph cp) 0 prev sel comp))

    st0 = mkSt ctx bound 5 0 (grammarDigest g0Bytes) "" none False
    st1 = mkSt ctx bound 5 0 (grammarDigest g1Bytes) "" none False
    stWalk = mkSt ctx bound 5 1 (walkDigest w0Bytes) "" none False

    stEmpty0 = mkSt ctxEmpty boundEmpty 5 0 (grammarDigest gEmptyBytes) "" none False
    stEmptyWalk = mkSt ctxEmpty boundEmpty 5 1 (walkDigest wEmptyBytes) "" none True

    stChunk0 = mkSt ctxChunk boundChunk 5 0 (grammarDigest gChunkBytes) "" none False
    stChunkWalk = mkSt ctxChunk boundChunk 5 1 (walkDigest wChunkBytes) "" none False

    gramRed i o op cp bud = Constr 1 [Constr 0 [I i, I o, op, B cp, I bud]]

    partialTx = stepTx tName [] st0 ownScript st1
    doneTx = stepTx tName [] st0 mintScanHash stWalk
    emptyDoneTx = stepTx tName [] stEmpty0 mintScanHash stEmptyWalk
    chunkDoneTx = stepTx tName chunkRefs stChunk0 mintScanHash stChunkWalk

    cases =
      [ spend params "valid: partial certify (budget=1) -> Certifying, self" Accept partialTx (gramRed 0 0 opF5 g0Bytes 1)
      , spend params "valid: complete certify (budget=2) -> Walking, complete=False -> mintScanHash" Accept doneTx (gramRed 0 0 opF5 g0Bytes 2)
      , spend params "valid: empty mint field -> Walking, complete=True -> mintScanHash" Accept emptyDoneTx (gramRed 0 0 opF5Empty gEmptyBytes 1)
      , spend params "valid: tier-3 certified chunked carriage" Accept chunkDoneTx (gramRed 0 0 opF5Chunk gChunkBytes 1)
      , spend params "budget=0 (echo state) refused" Reject (stepTx tName [] st0 ownScript st0) (gramRed 0 0 opF5 g0Bytes 0)
      , spend params "budget=17 (> 16) refused" Reject doneTx (gramRed 0 0 opF5 g0Bytes 17)
      , spend params "complete=True (echo state) refused" Reject (stepTx tName [] (mkSt ctx bound 5 0 (grammarDigest g0Bytes) "" none True) ownScript (mkSt ctx bound 5 0 (grammarDigest g0Bytes) "" none True)) (gramRed 0 0 opF5 g0Bytes 1)
      , spend params "selected=Some(...) refused" Reject (stepTx tName [] (mkSt ctx bound 5 0 (grammarDigest g0Bytes) "" (some (purposeV1D (coordD 1 0) hashA hashA)) False) mintScanHash stWalk) (gramRed 0 0 opF5 g0Bytes 2)
      , spend params "previous_policy non-empty refused" Reject (stepTx tName [] (mkSt ctx bound 5 0 (grammarDigest g0Bytes) hashA none False) mintScanHash stWalk) (gramRed 0 0 opF5 g0Bytes 2)
      , spend params "partial certify routed to mintScanHash refused" Reject (stepTx tName [] st0 mintScanHash st1) (gramRed 0 0 opF5 g0Bytes 1)
      , spend params "complete certify routed to ownHash refused" Reject (stepTx tName [] st0 ownScript stWalk) (gramRed 0 0 opF5 g0Bytes 2)
      , spend params "ShapeOnly: ProgressArgsV1 extra trailing field" (ShapeOnly "only the 5 ProgressArgsV1 fields are read") doneTx (Constr 1 [Constr 0 [I 0, I 0, opF5, B g0Bytes, I 2, I 9]])
      ]
        <> continueCases "claim_mint_grammar" params threadCs tName doneTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress mintScanHash) tx) in gramRed i o opF5 g0Bytes 2)
        <> cancelCases claimMintGrammarParams tName (some st0)

-- =============================================================================
-- 5. claim_mint_scan.main

claimMintScanTitle, claimMintScanElseTitle :: Text
claimMintScanTitle = "fraud_proofs/direct_script_derivation/claim_mint_scan.main.spend"
claimMintScanElseTitle = "fraud_proofs/direct_script_derivation/claim_mint_scan.main.else"

claimMintScanParams :: CurrencySymbol -> [Data]
claimMintScanParams thread = [B adjHash, B (symbolBytes thread), B fpPolicy]

claimMintScanTests :: Ledger -> TestTree
claimMintScanTests ledger =
  testGroup
    "claim_mint_scan"
    [ differentialPort ledger claimMintScanTitle cases
    , differentialPort ledger claimMintScanElseTitle (purposeCases params)
    ]
  where
    params = claimMintScanParams threadCs
    header = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
    tName = threadNameFor claimCat4 header

    mints = [mintPolicyItem hashA, mintPolicyItem hashB]
    tf = mkTxFixture baseBody {bMint = mints}
    tfEmpty = mkTxFixture baseBody {bMint = []}
    tfUnsorted = mkTxFixture baseBody {bMint = [mintPolicyItem hashB, mintPolicyItem hashA]}
    tfChunk = mkTxFixture baseBody {bMint = [chunkedMintPolicyItem hashA]}

    bound1 = boundV1D (forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 1 1))) tf.tfCompactForced False preRootA
    ctx1 = claimContextD (boundIndexD bound1 idxSample) none leafTargetD
    boundOor = boundV1D (forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 1 2))) tf.tfCompactForced False preRootA
    ctxOor = claimContextD (boundIndexD boundOor idxSample) none leafTargetD
    boundPtr = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False preRootA
    ctxPtr1 = claimContextD (boundIndexD boundPtr idxSample) none (ptrTargetD 0 (coordD 1 1))
    boundEmpty = boundV1D (forcedSubject tfEmpty.tfTxId "" (Just (reasonSrcMissing 1 0))) tfEmpty.tfCompactForced False preRootA
    ctxEmpty = claimContextD (boundIndexD boundEmpty idxSample) none leafTargetD
    boundUnsorted = boundV1D (forcedSubject tfUnsorted.tfTxId "" (Just (reasonSrcMissing 1 0))) tfUnsorted.tfCompactForced False preRootA
    ctxUnsorted = claimContextD (boundIndexD boundUnsorted idxSample) none leafTargetD
    boundChunk = boundV1D (forcedSubject tfChunk.tfTxId "" (Just (reasonSrcMissing 1 0))) tfChunk.tfCompactForced False preRootA
    ctxChunk = claimContextD (boundIndexD boundChunk idxSample) none leafTargetD

    obsMint1Dec = decisionStateV1D (sourceSelectionV1D (selectionV1D bound1 idxSample (coordD 1 1) (some (purposeV1D (coordD 1 1) hashB hashB))) none) True
    ctxSameObs = claimContextD (boundIndexD bound1 idxSample) (some obsMint1Dec) leafTargetD

    opF5 = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 5))
    opF5Acc = bodyOpening tf.tfCompactNormal (inlineC (tf.tfFields !! 5))
    opF5Empty = bodyOpening tfEmpty.tfCompactForced (inlineC (tfEmpty.tfFields !! 5))
    opF5Unsorted = bodyOpening tfUnsorted.tfCompactForced (inlineC (tfUnsorted.tfFields !! 5))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 5
    opF5Chunk = bodyOpening tfChunk.tfCompactForced chunkCarriage

    w0Bytes = walkCpAt tf.tfTxId 5 mints 0
    w1Bytes = walkCpAt tf.tfTxId 5 mints 1
    w2Bytes = walkCpAt tf.tfTxId 5 mints 2
    wEmptyBytes = walkCpAt tfEmpty.tfTxId 5 [] 0
    wUns0Bytes = walkCpAt tfUnsorted.tfTxId 5 [mintPolicyItem hashB, mintPolicyItem hashA] 0
    wChunk0Bytes = walkCpAt tfChunk.tfTxId 5 [chunkedMintPolicyItem hashA] 0
    wChunk1Bytes = walkCpAt tfChunk.tfTxId 5 [chunkedMintPolicyItem hashA] 1

    purp1 = purposeV1D (coordD 1 1) hashB hashB
    purp0 = purposeV1D (coordD 1 0) hashA hashA

    mkSt c idx b cp targ prev sel comp = claimMintStateD c (mintStateD idx (mintScanStateD (cursorD b 5 1 cp) targ prev sel comp))

    st1_0 = mkSt ctx1 idxSample bound1 (walkDigest w0Bytes) 1 "" none False
    st1_1 = mkSt ctx1 idxSample bound1 (walkDigest w1Bytes) 1 hashA none False
    st1_2 = mkSt ctx1 idxSample bound1 (walkDigest w2Bytes) 1 hashB (some purp1) True

    stOor_0 = mkSt ctxOor idxSample boundOor (walkDigest w0Bytes) 2 "" none False
    stOor_2 = mkSt ctxOor idxSample boundOor (walkDigest w2Bytes) 2 hashB none True
    stPtr_2 = mkSt ctxPtr1 idxSample boundPtr (walkDigest w2Bytes) 1 hashB (some purp1) True
    stEmpty_0 = mkSt ctxEmpty idxSample boundEmpty (walkDigest wEmptyBytes) 0 "" none True

    stChunk0 = mkSt ctxChunk idxSample boundChunk (walkDigest wChunk0Bytes) 0 "" none False
    stChunk1 = mkSt ctxChunk idxSample boundChunk (walkDigest wChunk1Bytes) 0 hashA (some purp0) True

    scanRed i o op cp bud = Constr 1 [Constr 0 [Constr 0 [I i, I o, op, B cp, I bud]]]
    finishRed i o op cp = Constr 1 [Constr 1 [Constr 0 [I i, I o, op, B cp]]]

    scanPage1Tx = stepTx tName [] st1_0 ownScript st1_1
    scanPage2Tx = stepTx tName [] st1_1 ownScript st1_2
    scanOorTx = stepTx tName [] stOor_0 ownScript stOor_2
    finExistTx = stepTx tName [] st1_2 adjHash (claimPurposeStateD ctx1 (factExistingD purp1))
    finOorTx = stepTx tName [] stOor_2 adjHash (claimPurposeStateD ctxOor (factImpossibleD (coordD 1 2)))
    finPtrTx = stepTx tName [] stPtr_2 adjHash (claimPurposeStateD ctxPtr1 (factExistingD purp1))
    finEmptyTx = stepTx tName [] stEmpty_0 adjHash (claimPurposeStateD ctxEmpty (factImpossibleD (coordD 1 0)))

    cases =
      [ spend params "valid Scan: page 1 (budget=1) -> self" Accept scanPage1Tx (scanRed 0 0 opF5 w0Bytes 1)
      , spend params "valid Scan: page 2 selects target_ordinal=1, complete=True -> self" Accept scanPage2Tx (scanRed 0 0 opF5 w1Bytes 1)
      , spend params "valid Scan: out-of-range target_ordinal=2 -> selected=None, complete=True" Accept scanOorTx (scanRed 0 0 opF5 w0Bytes 2)
      , spend params "valid Scan: tier-3 certified chunked carriage" Accept (stepTx tName chunkRefs stChunk0 ownScript stChunk1) (scanRed 0 0 opF5Chunk wChunk0Bytes 1)
      , spend params "Scan: budget=0 (echo state) refused" Reject (stepTx tName [] st1_0 ownScript st1_0) (scanRed 0 0 opF5 w0Bytes 0)
      , spend params "Scan: budget=17 (> 16) refused" Reject scanPage1Tx (scanRed 0 0 opF5 w0Bytes 17)
      , spend params "Scan: complete=True (echo state) refused" Reject (stepTx tName [] st1_2 ownScript st1_2) (scanRed 0 0 opF5 w2Bytes 1)
      , spend params "Scan: unsorted mint policy order refused" Reject (stepTx tName [] (mkSt ctxUnsorted idxSample boundUnsorted (walkDigest wUns0Bytes) 0 "" none False) ownScript (mkSt ctxUnsorted idxSample boundUnsorted (walkDigest (walkCpAt tfUnsorted.tfTxId 5 [mintPolicyItem hashB, mintPolicyItem hashA] 2)) 0 hashA (some (purposeV1D (coordD 1 0) hashB hashB)) True)) (scanRed 0 0 opF5Unsorted wUns0Bytes 2)
      , spend params "valid Finish: in-range selected=Some -> ExistingPurpose -> adjHash" Accept finExistTx (finishRed 0 0 opF5 w2Bytes)
      , spend params "valid Finish: out-of-range selected=None (idx=2 >= count=2) -> ImpossiblePurpose" Accept finOorTx (finishRed 0 0 opF5 w2Bytes)
      , spend params "valid Finish: RedeemerPointer -> ExistingPurpose" Accept finPtrTx (finishRed 0 0 opF5Acc w2Bytes)
      , spend params "valid Finish: empty mint field (idx=0 >= count=0) -> ImpossiblePurpose" Accept finEmptyTx (finishRed 0 0 opF5Empty wEmptyBytes)
      , spend params "Finish: scan.complete=False refused (even with exhausted checkpoint)" Reject (stepTx tName [] (mkSt ctx1 idxSample bound1 (walkDigest w2Bytes) 1 hashB (some purp1) False) adjHash (claimPurposeStateD ctx1 (factExistingD purp1))) (finishRed 0 0 opF5 w2Bytes)
      , spend params "Finish: unexhausted walk checkpoint refused" Reject (stepTx tName [] (mkSt ctx1 idxSample bound1 (walkDigest w1Bytes) 1 hashA (some purp1) True) adjHash (claimPurposeStateD ctx1 (factExistingD purp1))) (finishRed 0 0 opF5 w1Bytes)
      , spend params "Finish: target_ordinal != coordinate.index refused" Reject (stepTx tName [] (mkSt ctx1 idxSample bound1 (walkDigest w2Bytes) 0 hashB (some purp1) True) adjHash (claimPurposeStateD ctx1 (factExistingD purp1))) (finishRed 0 0 opF5 w2Bytes)
      , spend params "Finish: selected=None when idx < count (1 < 2) refused" Reject (stepTx tName [] (mkSt ctx1 idxSample bound1 (walkDigest w2Bytes) 1 hashB none True) adjHash (claimPurposeStateD ctx1 (factImpossibleD (coordD 1 1)))) (finishRed 0 0 opF5 w2Bytes)
      , spend params "Finish: selected=Some with wrong coordinate refused" Reject (stepTx tName [] (mkSt ctx1 idxSample bound1 (walkDigest w2Bytes) 1 hashB (some purp0) True) adjHash (claimPurposeStateD ctx1 (factExistingD purp0))) (finishRed 0 0 opF5 w2Bytes)
      , spend params "Finish: reopened source_index != context.bound.source_index refused" Reject (stepTx tName [] (mkSt ctx1 (sourceIndexD rootA 9) bound1 (walkDigest w2Bytes) 1 hashB (some purp1) True) adjHash (claimPurposeStateD ctx1 (factExistingD purp1))) (finishRed 0 0 opF5 w2Bytes)
      , spend params "Finish: coordinate matches observed refused" Reject (stepTx tName [] (mkSt ctxSameObs idxSample bound1 (walkDigest w2Bytes) 1 hashB (some purp1) True) adjHash (claimPurposeStateD ctxSameObs (factExistingD purp1))) (finishRed 0 0 opF5 w2Bytes)
      , spend params "Finish: wrong target hash (ownHash) refused" Reject (stepTx tName [] st1_2 ownScript (claimPurposeStateD ctx1 (factExistingD purp1))) (finishRed 0 0 opF5 w2Bytes)
      , spend params "ShapeOnly: Finish extra trailing field inside args" (ShapeOnly "only the 4 FinishOpeningArgsV1 fields are read") finExistTx (Constr 1 [Constr 1 [Constr 0 [I 0, I 0, opF5, B w2Bytes, I 9]]])
      ]
        <> continueCases "claim_mint_scan" params threadCs tName finExistTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress adjHash) tx) in finishRed i o opF5 w2Bytes)
        <> cancelCases claimMintScanParams tName (some st1_2)

-- =============================================================================
-- 6. claim_receive_grammar.main

claimReceiveGrammarTitle, claimReceiveGrammarElseTitle :: Text
claimReceiveGrammarTitle = "fraud_proofs/direct_script_derivation/claim_receive_grammar.main.spend"
claimReceiveGrammarElseTitle = "fraud_proofs/direct_script_derivation/claim_receive_grammar.main.else"

claimReceiveGrammarParams :: CurrencySymbol -> [Data]
claimReceiveGrammarParams thread = [B recOutHash, B (symbolBytes thread), B fpPolicy]

claimReceiveGrammarTests :: Ledger -> TestTree
claimReceiveGrammarTests ledger =
  testGroup
    "claim_receive_grammar"
    [ differentialPort ledger claimReceiveGrammarTitle cases
    , differentialPort ledger claimReceiveGrammarElseTitle (purposeCases params)
    ]
  where
    params = claimReceiveGrammarParams threadCs
    header = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
    tName = threadNameFor claimCat4 header

    outs = [outputItem True True 0 hashA, outputItem False False 0 hashKey]
    tf = mkTxFixture baseBody {bOutputs = outs}
    tfEmpty = mkTxFixture baseBody {bOutputs = []}
    tfChunk = mkTxFixture baseBody {bOutputs = [chunkedOutputItem hashA]}

    bound = boundV1D (forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 3 0))) tf.tfCompactForced False preRootA
    ctx = claimContextD (boundIndexD bound idxSample) none leafTargetD
    boundEmpty = boundV1D (forcedSubject tfEmpty.tfTxId "" (Just (reasonSrcMissing 3 0))) tfEmpty.tfCompactForced False preRootA
    ctxEmpty = claimContextD (boundIndexD boundEmpty idxSample) none leafTargetD
    boundChunk = boundV1D (forcedSubject tfChunk.tfTxId "" (Just (reasonSrcMissing 3 0))) tfChunk.tfCompactForced False preRootA
    ctxChunk = claimContextD (boundIndexD boundChunk idxSample) none leafTargetD

    opF2 = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 2))
    opF2Empty = bodyOpening tfEmpty.tfCompactForced (inlineC (tfEmpty.tfFields !! 2))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 2
    opF2Chunk = bodyOpening tfChunk.tfCompactForced chunkCarriage

    g0Bytes = grammarCpAt tf.tfTxId 2 outs 0
    g1Bytes = grammarCpAt tf.tfTxId 2 outs 1
    w0Bytes = walkCpAt tf.tfTxId 2 outs 0
    gEmptyBytes = grammarCpAt tfEmpty.tfTxId 2 [] 0
    wEmptyBytes = walkCpAt tfEmpty.tfTxId 2 [] 0
    gChunkBytes = grammarCpAt tfChunk.tfTxId 2 [chunkedOutputItem hashA] 0
    wChunkBytes = walkCpAt tfChunk.tfTxId 2 [chunkedOutputItem hashA] 0

    mkSt c b ph cp root cnt comp = claimReceiveOutStateD c 0 (outputStateD (cursorD b 2 ph cp) idxSample root cnt comp)

    st0 = mkSt ctx bound 0 (grammarDigest g0Bytes) emptyRoot 0 False
    st1 = mkSt ctx bound 0 (grammarDigest g1Bytes) emptyRoot 0 False
    stWalk = mkSt ctx bound 1 (walkDigest w0Bytes) emptyRoot 0 False
    stEmpty0 = mkSt ctxEmpty boundEmpty 0 (grammarDigest gEmptyBytes) emptyRoot 0 False
    stEmptyWalk = mkSt ctxEmpty boundEmpty 1 (walkDigest wEmptyBytes) emptyRoot 0 True
    stChunk0 = mkSt ctxChunk boundChunk 0 (grammarDigest gChunkBytes) emptyRoot 0 False
    stChunkWalk = mkSt ctxChunk boundChunk 1 (walkDigest wChunkBytes) emptyRoot 0 False

    gramRed i o op cp bud = Constr 1 [Constr 0 [I i, I o, op, B cp, I bud]]

    partialTx = stepTx tName [] st0 ownScript st1
    doneTx = stepTx tName [] st0 recOutHash stWalk

    cases =
      [ spend params "valid: partial certify (budget=1) -> Certifying, self" Accept partialTx (gramRed 0 0 opF2 g0Bytes 1)
      , spend params "valid: complete certify (budget=2) -> Walking, complete=False -> recOutHash" Accept doneTx (gramRed 0 0 opF2 g0Bytes 2)
      , spend params "valid: empty outputs -> Walking, complete=True -> recOutHash" Accept (stepTx tName [] stEmpty0 recOutHash stEmptyWalk) (gramRed 0 0 opF2Empty gEmptyBytes 1)
      , spend params "valid: tier-3 certified chunked carriage" Accept (stepTx tName chunkRefs stChunk0 recOutHash stChunkWalk) (gramRed 0 0 opF2Chunk gChunkBytes 1)
      , spend params "budget=0 (echo state) refused" Reject (stepTx tName [] st0 ownScript st0) (gramRed 0 0 opF2 g0Bytes 0)
      , spend params "budget=17 (> scan_batch 16) refused" Reject doneTx (gramRed 0 0 opF2 g0Bytes 17)
      , spend params "complete=True (echo state) refused" Reject (stepTx tName [] (mkSt ctx bound 0 (grammarDigest g0Bytes) emptyRoot 0 True) ownScript (mkSt ctx bound 0 (grammarDigest g0Bytes) emptyRoot 0 True)) (gramRed 0 0 opF2 g0Bytes 1)
      , spend params "credential_count != 0 refused" Reject (stepTx tName [] (mkSt ctx bound 0 (grammarDigest g0Bytes) emptyRoot 1 False) recOutHash stWalk) (gramRed 0 0 opF2 g0Bytes 2)
      , spend params "credential_root != emptyRoot refused" Reject (stepTx tName [] (mkSt ctx bound 0 (grammarDigest g0Bytes) rootA 0 False) recOutHash stWalk) (gramRed 0 0 opF2 g0Bytes 2)
      , spend params "partial certify routed to recOutHash refused" Reject (stepTx tName [] st0 recOutHash st1) (gramRed 0 0 opF2 g0Bytes 1)
      , spend params "complete certify routed to ownHash refused" Reject (stepTx tName [] st0 ownScript stWalk) (gramRed 0 0 opF2 g0Bytes 2)
      , spend params "ShapeOnly: ProgressArgsV1 extra trailing field" (ShapeOnly "only the 5 ProgressArgsV1 fields are read") doneTx (Constr 1 [Constr 0 [I 0, I 0, opF2, B g0Bytes, I 2, I 9]])
      ]
        <> continueCases "claim_receive_grammar" params threadCs tName doneTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress recOutHash) tx) in gramRed i o opF2 g0Bytes 2)
        <> cancelCases claimReceiveGrammarParams tName (some st0)

-- =============================================================================
-- 7. claim_receive_outputs.main

claimReceiveOutputsTitle, claimReceiveOutputsElseTitle :: Text
claimReceiveOutputsTitle = "fraud_proofs/direct_script_derivation/claim_receive_outputs.main.spend"
claimReceiveOutputsElseTitle = "fraud_proofs/direct_script_derivation/claim_receive_outputs.main.else"

claimReceiveOutputsParams :: CurrencySymbol -> [Data]
claimReceiveOutputsParams thread = [B recFinHash, B (symbolBytes thread), B fpPolicy]

claimReceiveOutputsTests :: Ledger -> TestTree
claimReceiveOutputsTests ledger =
  testGroup
    "claim_receive_outputs"
    [ differentialPort ledger claimReceiveOutputsTitle cases
    , differentialPort ledger claimReceiveOutputsElseTitle (purposeCases params)
    ]
  where
    params = claimReceiveOutputsParams threadCs
    header = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
    tName = threadNameFor claimCat4 header

    -- 3 outputs: 0 = key (no cred), 1 = script hashA (first), 2 = script hashA (repeated)
    outKey = outputItem False False 0 hashKey
    outScriptA = outputItem True True 0 hashA
    outs = [outKey, outScriptA, outScriptA]
    tf = mkTxFixture baseBody {bOutputs = outs}
    tfChunk = mkTxFixture baseBody {bOutputs = [chunkedOutputItem hashA]}

    bound = boundV1D (forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 3 0))) tf.tfCompactForced False preRootA
    ctx = claimContextD (boundIndexD bound idxSample) none leafTargetD
    boundChunk = boundV1D (forcedSubject tfChunk.tfTxId "" (Just (reasonSrcMissing 3 0))) tfChunk.tfCompactForced False preRootA
    ctxChunk = claimContextD (boundIndexD boundChunk idxSample) none leafTargetD

    opF2 = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 2))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 2
    opF2Chunk = bodyOpening tfChunk.tfCompactForced chunkCarriage

    w0 = walkCpAt tf.tfTxId 2 outs 0
    w1 = walkCpAt tf.tfTxId 2 outs 1
    w2 = walkCpAt tf.tfTxId 2 outs 2
    w3 = walkCpAt tf.tfTxId 2 outs 3
    wChunk0 = walkCpAt tfChunk.tfTxId 2 [chunkedOutputItem hashA] 0
    wChunk1 = walkCpAt tfChunk.tfTxId 2 [chunkedOutputItem hashA] 1

    root1A = singleLeafRoot hashA (serialise (I 1))
    root0A = singleLeafRoot hashA (serialise (I 0))

    mkSt c b cp root cnt comp = claimReceiveOutStateD c 0 (outputStateD (cursorD b 2 1 cp) idxSample root cnt comp)
    st0 = mkSt ctx bound (walkDigest w0) emptyRoot 0 False
    st1 = mkSt ctx bound (walkDigest w1) emptyRoot 0 False
    st2 = mkSt ctx bound (walkDigest w2) root1A 1 False
    st3 = mkSt ctx bound (walkDigest w3) root1A 1 True
    stChunk0 = mkSt ctxChunk boundChunk (walkDigest wChunk0) emptyRoot 0 False
    stChunk1 = mkSt ctxChunk boundChunk (walkDigest wChunk1) root0A 1 True

    scanRed i o op cp ws = Constr 1 [Constr 0 [I i, I o, op, B cp, List ws]]
    finishRed i o = Constr 1 [Constr 1 [I i, I o]]

    finishTx = stepTx tName [] st3 recFinHash st3

    cases =
      [ spend params "valid Scan: NoCredential (key output) -> self" Accept (stepTx tName [] st0 ownScript st1) (scanRed 0 0 opF2 w0 [noCredW])
      , spend params "valid Scan: FirstCredential (script output) -> MPF insert -> self" Accept (stepTx tName [] st1 ownScript st2) (scanRed 0 0 opF2 w1 [firstCredW (List [])])
      , spend params "valid Scan: RepeatedCredential (second script output) -> complete=True -> self" Accept (stepTx tName [] st2 ownScript st3) (scanRed 0 0 opF2 w2 [repCredW 1 (List [])])
      , spend params "valid Scan: all 3 outputs in one batch -> complete=True -> self" Accept (stepTx tName [] st0 ownScript st3) (scanRed 0 0 opF2 w0 [noCredW, firstCredW (List []), repCredW 1 (List [])])
      , spend params "valid Scan: tier-3 certified chunked carriage" Accept (stepTx tName chunkRefs stChunk0 ownScript stChunk1) (scanRed 0 0 opF2Chunk wChunk0 [firstCredW (List [])])
      , spend params "Scan: witnesses=[] (echo state) refused" Reject (stepTx tName [] st0 ownScript st0) (scanRed 0 0 opF2 w0 [])
      , spend params "Scan: complete=True (echo state) refused" Reject (stepTx tName [] st3 ownScript st3) (scanRed 0 0 opF2 w3 [noCredW])
      , spend params "Scan: NoCredential on script output refused" Reject (stepTx tName [] st1 ownScript (mkSt ctx bound (walkDigest w2) emptyRoot 0 False)) (scanRed 0 0 opF2 w1 [noCredW])
      , spend params "Scan: FirstCredential on key output refused" Reject (stepTx tName [] st0 ownScript st1) (scanRed 0 0 opF2 w0 [firstCredW (List [])])
      , spend params "Scan: RepeatedCredential with wrong first_output_index refused" Reject (stepTx tName [] st2 ownScript st3) (scanRed 0 0 opF2 w2 [repCredW 0 (List [])])
      , spend params "Scan: wrong target hash (recFinHash) refused" Reject (stepTx tName [] st0 recFinHash st1) (scanRed 0 0 opF2 w0 [noCredW])
      , spend params "valid Finish: completed state forwarded unchanged -> recFinHash" Accept finishTx (finishRed 0 0)
      , spend params "valid Finish: uncompleted state also forwarded unchanged (finish role checks exhaustion)" Accept (stepTx tName [] st1 recFinHash st1) (finishRed 0 0)
      , spend params "Finish: mutated output state refused" Reject (stepTx tName [] st3 recFinHash st2) (finishRed 0 0)
      , spend params "Finish: wrong target hash (ownHash) refused" Reject (stepTx tName [] st3 ownScript st3) (finishRed 0 0)
      , spend params "ShapeOnly: Finish extra trailing field" (ShapeOnly "only input_index and output_index are read on Finish") finishTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
      ]
        <> continueCases "claim_receive_outputs" params threadCs tName finishTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress recFinHash) tx) in finishRed i o)
        <> cancelCases claimReceiveOutputsParams tName (some st3)

-- =============================================================================
-- 8. claim_receive_finish.main

claimReceiveFinishTitle, claimReceiveFinishElseTitle :: Text
claimReceiveFinishTitle = "fraud_proofs/direct_script_derivation/claim_receive_finish.main.spend"
claimReceiveFinishElseTitle = "fraud_proofs/direct_script_derivation/claim_receive_finish.main.else"

claimReceiveFinishParams :: CurrencySymbol -> [Data]
claimReceiveFinishParams thread = [B recDeclHash, B (symbolBytes thread), B fpPolicy]

claimReceiveFinishTests :: Ledger -> TestTree
claimReceiveFinishTests ledger =
  testGroup
    "claim_receive_finish"
    [ differentialPort ledger claimReceiveFinishTitle cases
    , differentialPort ledger claimReceiveFinishElseTitle (purposeCases params)
    ]
  where
    params = claimReceiveFinishParams threadCs
    header = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
    tName = threadNameFor claimCat4 header

    outs = [outputItem True True 0 hashA]
    tf = mkTxFixture baseBody {bOutputs = outs}
    tfEmpty = mkTxFixture baseBody {bOutputs = []}
    tfChunk = mkTxFixture baseBody {bOutputs = [chunkedOutputItem hashA]}

    bound = boundV1D (forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 3 0))) tf.tfCompactForced False preRootA
    ctx = claimContextD (boundIndexD bound idxSample) none leafTargetD
    boundEmpty = boundV1D (forcedSubject tfEmpty.tfTxId "" (Just (reasonSrcMissing 3 0))) tfEmpty.tfCompactForced False preRootA
    ctxEmpty = claimContextD (boundIndexD boundEmpty idxSample) none leafTargetD
    boundChunk = boundV1D (forcedSubject tfChunk.tfTxId "" (Just (reasonSrcMissing 3 0))) tfChunk.tfCompactForced False preRootA
    ctxChunk = claimContextD (boundIndexD boundChunk idxSample) none leafTargetD

    opF2 = bodyOpening tf.tfCompactForced (inlineC (tf.tfFields !! 2))
    opF2Empty = bodyOpening tfEmpty.tfCompactForced (inlineC (tfEmpty.tfFields !! 2))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 2
    opF2Chunk = bodyOpening tfChunk.tfCompactForced chunkCarriage

    w0Bytes = walkCpAt tf.tfTxId 2 outs 0
    w1Bytes = walkCpAt tf.tfTxId 2 outs 1
    wEmptyBytes = walkCpAt tfEmpty.tfTxId 2 [] 0
    wChunk1Bytes = walkCpAt tfChunk.tfTxId 2 [chunkedOutputItem hashA] 1

    root0A = singleLeafRoot hashA (serialise (I 0))

    inSt = claimReceiveOutStateD ctx 0 (outputStateD (cursorD bound 2 1 (walkDigest w1Bytes)) idxSample root0A 1 True)
    inStUnfinished = claimReceiveOutStateD ctx 0 (outputStateD (cursorD bound 2 1 (walkDigest w0Bytes)) idxSample emptyRoot 0 False)
    outDecl = claimReceiveDeclStateD ctx (declStateD bound idxSample root0A 1 emptyRoot 0 "" (some (I 0)) none)

    inEmptySt = claimReceiveOutStateD ctxEmpty 2 (outputStateD (cursorD boundEmpty 2 1 (walkDigest wEmptyBytes)) idxSample emptyRoot 0 True)
    outEmptyDecl = claimReceiveDeclStateD ctxEmpty (declStateD boundEmpty idxSample emptyRoot 0 emptyRoot 0 "" (some (I 2)) none)

    inChunkSt = claimReceiveOutStateD ctxChunk 0 (outputStateD (cursorD boundChunk 2 1 (walkDigest wChunk1Bytes)) idxSample root0A 1 True)
    outChunkDecl = claimReceiveDeclStateD ctxChunk (declStateD boundChunk idxSample root0A 1 emptyRoot 0 "" (some (I 0)) none)

    finRed i o op cp = Constr 1 [Constr 0 [I i, I o, op, B cp]]

    okTx = stepTx tName [] inSt recDeclHash outDecl

    cases =
      [ spend params "valid: completed outputs -> DeclarationStateV1 with target_ordinal=Some(0)" Accept okTx (finRed 0 0 opF2 w1Bytes)
      , spend params "valid: empty outputs -> DeclarationStateV1 preserving target_ordinal=Some(2)" Accept (stepTx tName [] inEmptySt recDeclHash outEmptyDecl) (finRed 0 0 opF2Empty wEmptyBytes)
      , spend params "valid: tier-3 certified chunked carriage" Accept (stepTx tName chunkRefs inChunkSt recDeclHash outChunkDecl) (finRed 0 0 opF2Chunk wChunk1Bytes)
      , spend params "unexhausted walk checkpoint refused" Reject (stepTx tName [] inStUnfinished recDeclHash (claimReceiveDeclStateD ctx (declStateD bound idxSample emptyRoot 0 emptyRoot 0 "" (some (I 0)) none))) (finRed 0 0 opF2 w0Bytes)
      , spend params "wrong checkpoint bytes refused" Reject okTx (finRed 0 0 opF2 w0Bytes)
      , spend params "dropped target_ordinal (None instead of Some(0)) refused" Reject (stepTx tName [] inSt recDeclHash (claimReceiveDeclStateD ctx (declStateD bound idxSample root0A 1 emptyRoot 0 "" none none))) (finRed 0 0 opF2 w1Bytes)
      , spend params "wrong target hash refused" Reject (stepTx tName [] inSt adjHash outDecl) (finRed 0 0 opF2 w1Bytes)
      , spend params "ShapeOnly: FinishOpeningArgsV1 extra trailing field" (ShapeOnly "only the 4 FinishOpeningArgsV1 fields are read") okTx (Constr 1 [Constr 0 [I 0, I 0, opF2, B w1Bytes, I 9]])
      ]
        <> continueCases "claim_receive_finish" params threadCs tName okTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress recDeclHash) tx) in finRed i o opF2 w1Bytes)
        <> cancelCases claimReceiveFinishParams tName (some inSt)

-- =============================================================================
-- 9. claim_receive_declaration.main

claimReceiveDeclarationTitle, claimReceiveDeclarationElseTitle :: Text
claimReceiveDeclarationTitle = "fraud_proofs/direct_script_derivation/claim_receive_declaration.main.spend"
claimReceiveDeclarationElseTitle = "fraud_proofs/direct_script_derivation/claim_receive_declaration.main.else"

claimReceiveDeclarationParams :: CurrencySymbol -> [Data]
claimReceiveDeclarationParams thread = [B adjHash, B (symbolBytes thread)]

claimReceiveDeclarationTests :: Ledger -> TestTree
claimReceiveDeclarationTests ledger =
  testGroup
    "claim_receive_declaration"
    [ differentialPort ledger claimReceiveDeclarationTitle cases
    , differentialPort ledger claimReceiveDeclarationElseTitle (purposeCases params)
    ]
  where
    params = claimReceiveDeclarationParams threadCs
    header = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
    tName = threadNameFor claimCat4 header

    tf = mkTxFixture baseBody
    bound1 = boundV1D (forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 3 1))) tf.tfCompactForced False preRootA
    ctx1 = claimContextD (boundIndexD bound1 idxSample) none leafTargetD
    boundOor = boundV1D (forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 3 2))) tf.tfCompactForced False preRootA
    ctxOor = claimContextD (boundIndexD boundOor idxSample) none leafTargetD
    boundPtr = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False preRootA
    ctxPtr1 = claimContextD (boundIndexD boundPtr idxSample) none (ptrTargetD 0 (coordD 3 1))
    boundEmpty = boundV1D (forcedSubject tf.tfTxId "" (Just (reasonSrcMissing 3 0))) tf.tfCompactForced False preRootA
    ctxEmpty = claimContextD (boundIndexD boundEmpty idxSample) none leafTargetD

    purp1 = purposeV1D (coordD 3 1) hashB hashB
    purp0 = purposeV1D (coordD 3 0) hashA hashA
    obsRec1Dec = decisionStateV1D (sourceSelectionV1D (selectionV1D bound1 idxSample (coordD 3 1) (some purp1)) none) True
    ctxSameObs = claimContextD (boundIndexD bound1 idxSample) (some obsRec1Dec) leafTargetD

    rootAOnly = singleLeafRoot hashA (serialise (I 0))
    (rootAB, _, proofB) = twoLeafMpf (hashA, serialise (I 0)) (hashB, serialise (I 2))

    entA = declaredCredD hashA 0 (List [])
    entB = declaredCredD hashB 2 proofB

    st1_0 = claimReceiveDeclStateD ctx1 (declStateD bound1 idxSample rootAB 2 emptyRoot 0 "" (some (I 1)) none)
    st1_1 = claimReceiveDeclStateD ctx1 (declStateD bound1 idxSample rootAB 2 rootAOnly 1 hashA (some (I 1)) none)
    st1_2 = claimReceiveDeclStateD ctx1 (declStateD bound1 idxSample rootAB 2 rootAB 2 hashB (some (I 1)) (some (receivePurposeD purp1 2)))

    stOor_0 = claimReceiveDeclStateD ctxOor (declStateD boundOor idxSample rootAB 2 emptyRoot 0 "" (some (I 2)) none)
    stOor_2 = claimReceiveDeclStateD ctxOor (declStateD boundOor idxSample rootAB 2 rootAB 2 hashB (some (I 2)) none)

    stPtr_2 = claimReceiveDeclStateD ctxPtr1 (declStateD boundPtr idxSample rootAB 2 rootAB 2 hashB (some (I 1)) (some (receivePurposeD purp1 2)))
    stEmpty_0 = claimReceiveDeclStateD ctxEmpty (declStateD boundEmpty idxSample emptyRoot 0 emptyRoot 0 "" (some (I 0)) none)

    scanRed i o es = Constr 1 [Constr 0 [I i, I o, List es]]
    finishRed i o = Constr 1 [Constr 1 [I i, I o]]

    finExistTx = stepTx tName [] st1_2 adjHash (claimPurposeStateD ctx1 (factExistingD purp1))
    finOorTx = stepTx tName [] stOor_2 adjHash (claimPurposeStateD ctxOor (factImpossibleD (coordD 3 2)))
    finPtrTx = stepTx tName [] stPtr_2 adjHash (claimPurposeStateD ctxPtr1 (factExistingD purp1))
    finEmptyTx = stepTx tName [] stEmpty_0 adjHash (claimPurposeStateD ctxEmpty (factImpossibleD (coordD 3 0)))

    cases =
      [ spend params "valid Scan: 1 entry -> self" Accept (stepTx tName [] st1_0 ownScript st1_1) (scanRed 0 0 [entA])
      , spend params "valid Scan: 2 entries in one batch captures target_ordinal=1 -> self" Accept (stepTx tName [] st1_0 ownScript st1_2) (scanRed 0 0 [entA, entB])
      , spend params "valid Scan: out-of-range target_ordinal=2 keeps selected=None -> self" Accept (stepTx tName [] stOor_0 ownScript stOor_2) (scanRed 0 0 [entA, entB])
      , spend params "Scan: empty entries=[] (echo state) refused" Reject (stepTx tName [] st1_0 ownScript st1_0) (scanRed 0 0 [])
      , spend params "Scan: 17 entries (> scan_batch 16) refused" Reject (stepTx tName [] (claimReceiveDeclStateD ctx1 (declStateD bound1 idxSample rootAB 20 emptyRoot 0 "" (some (I 1)) none)) ownScript st1_2) (scanRed 0 0 (replicate 17 entA))
      , spend params "Scan: unsorted credentials (hashB then hashA) refused" Reject (stepTx tName [] st1_0 ownScript st1_2) (scanRed 0 0 [declaredCredD hashB 2 (List []), declaredCredD hashA 0 (List [])])
      , spend params "Scan: negative first_output_index refused" Reject (stepTx tName [] st1_0 ownScript st1_1) (scanRed 0 0 [declaredCredD hashA (-1) (List [])])
      , spend params "Scan: wrong target hash (adjHash) refused" Reject (stepTx tName [] st1_0 adjHash st1_1) (scanRed 0 0 [entA])
      , spend params "valid Finish: in-range selected=Some -> ExistingPurpose -> adjHash" Accept finExistTx (finishRed 0 0)
      , spend params "valid Finish: out-of-range selected=None (idx=2 >= count=2) -> ImpossiblePurpose" Accept finOorTx (finishRed 0 0)
      , spend params "valid Finish: RedeemerPointer -> ExistingPurpose" Accept finPtrTx (finishRed 0 0)
      , spend params "valid Finish: empty outputs (idx=0 >= count=0) -> ImpossiblePurpose" Accept finEmptyTx (finishRed 0 0)
      , spend params "Finish: declared_count != expected_count refused" Reject (stepTx tName [] st1_1 adjHash (claimPurposeStateD ctx1 (factImpossibleD (coordD 3 1)))) (finishRed 0 0)
      , spend params "Finish: declared_root != output_root refused" Reject (stepTx tName [] (claimReceiveDeclStateD ctx1 (declStateD bound1 idxSample rootAOnly 2 rootAB 2 hashB (some (I 1)) (some (receivePurposeD purp1 2)))) adjHash (claimPurposeStateD ctx1 (factExistingD purp1))) (finishRed 0 0)
      , spend params "Finish: target_ordinal mismatch refused" Reject (stepTx tName [] (claimReceiveDeclStateD ctx1 (declStateD bound1 idxSample rootAB 2 rootAB 2 hashB (some (I 0)) (some (receivePurposeD purp1 2)))) adjHash (claimPurposeStateD ctx1 (factExistingD purp1))) (finishRed 0 0)
      , spend params "Finish: selected=None when idx < declared_count refused" Reject (stepTx tName [] (claimReceiveDeclStateD ctx1 (declStateD bound1 idxSample rootAB 2 rootAB 2 hashB (some (I 1)) none)) adjHash (claimPurposeStateD ctx1 (factImpossibleD (coordD 3 1)))) (finishRed 0 0)
      , spend params "Finish: selected=Some with mismatched coordinate refused" Reject (stepTx tName [] (claimReceiveDeclStateD ctx1 (declStateD bound1 idxSample rootAB 2 rootAB 2 hashB (some (I 1)) (some (receivePurposeD purp0 0)))) adjHash (claimPurposeStateD ctx1 (factExistingD purp0))) (finishRed 0 0)
      , spend params "Finish: reopened source_index != context.bound.source_index refused" Reject (stepTx tName [] (claimReceiveDeclStateD ctx1 (declStateD bound1 (sourceIndexD rootA 9) rootAB 2 rootAB 2 hashB (some (I 1)) (some (receivePurposeD purp1 2)))) adjHash (claimPurposeStateD ctx1 (factExistingD purp1))) (finishRed 0 0)
      , spend params "Finish: coordinate matches observed refused" Reject (stepTx tName [] (claimReceiveDeclStateD ctxSameObs (declStateD bound1 idxSample rootAB 2 rootAB 2 hashB (some (I 1)) (some (receivePurposeD purp1 2)))) adjHash (claimPurposeStateD ctxSameObs (factExistingD purp1))) (finishRed 0 0)
      , spend params "Finish: wrong target hash (ownHash) refused" Reject (stepTx tName [] st1_2 ownScript (claimPurposeStateD ctx1 (factExistingD purp1))) (finishRed 0 0)
      , spend params "ShapeOnly: Finish extra trailing field" (ShapeOnly "only input_index and output_index are read on Finish") finExistTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
      ]
        <> continueCases "claim_receive_declaration" params threadCs tName finExistTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress adjHash) tx) in finishRed i o)
        <> cancelCases claimReceiveDeclarationParams tName (some st1_2)

-- =============================================================================
-- 10. claimed_redeemer_grammar.main

claimedRedeemerGrammarTitle, claimedRedeemerGrammarElseTitle :: Text
claimedRedeemerGrammarTitle = "fraud_proofs/direct_script_derivation/claimed_redeemer_grammar.main.spend"
claimedRedeemerGrammarElseTitle = "fraud_proofs/direct_script_derivation/claimed_redeemer_grammar.main.else"

claimedRedeemerGrammarParams :: CurrencySymbol -> [Data]
claimedRedeemerGrammarParams thread = [B claimedScanHash, B (symbolBytes thread), B fpPolicy]

claimedRedeemerGrammarTests :: Ledger -> TestTree
claimedRedeemerGrammarTests ledger =
  testGroup
    "claimed_redeemer_grammar"
    [ differentialPort ledger claimedRedeemerGrammarTitle cases
    , differentialPort ledger claimedRedeemerGrammarElseTitle (purposeCases params)
    ]
  where
    params = claimedRedeemerGrammarParams threadCs
    header = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
    tName = threadNameFor claimCat4 header

    reds = [redeemerItem 0 0, redeemerItem 1 0]
    tf = mkTxFixture baseBody {bRedeemers = reds}
    tfEmpty = mkTxFixture baseBody {bRedeemers = []}
    tfChunk = mkTxFixture baseBody {bRedeemers = [chunkedRedeemerItem 0 0]}

    mkAuth t =
      let b = boundV1D (forcedSubject t.tfTxId "" (Just (reasonRedMissing 0 0))) t.tfCompactForced False preRootA
          c = coordD 0 0
          sel = selectionV1D b idxSample c (some (purposeV1D c hashA hashA))
          src = sourceV1D 3 hashA
       in (b, claimContextD (boundIndexD b idxSample) none leafTargetD, sourceSelectionV1D sel (some src))

    (bound, ctx, auth) = mkAuth tf
    (boundEmpty, ctxEmpty, authEmpty) = mkAuth tfEmpty
    (boundChunk, ctxChunk, authChunk) = mkAuth tfChunk

    opF8 = witnessOpening tf.tfCompactForced tf.tfWitnessSetData (inlineC (tf.tfFields !! 8))
    opF8Empty = witnessOpening tfEmpty.tfCompactForced tfEmpty.tfWitnessSetData (inlineC (tfEmpty.tfFields !! 8))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 8
    opF8Chunk = witnessOpening tfChunk.tfCompactForced tfChunk.tfWitnessSetData chunkCarriage

    g0Bytes = grammarCpAt tf.tfTxId 8 reds 0
    g1Bytes = grammarCpAt tf.tfTxId 8 reds 1
    w0Bytes = walkCpAt tf.tfTxId 8 reds 0
    gEmptyBytes = grammarCpAt tfEmpty.tfTxId 8 [] 0
    wEmptyBytes = walkCpAt tfEmpty.tfTxId 8 [] 0
    gChunkBytes = grammarCpAt tfChunk.tfTxId 8 [chunkedRedeemerItem 0 0] 0
    wChunkBytes = walkCpAt tfChunk.tfTxId 8 [chunkedRedeemerItem 0 0] 0

    mkSt c a b ph cp found comp = claimedRedeemerScanD c (scanStateD a (pointerStateD (cursorD b 8 ph cp) (coordD 0 0) found comp))

    st0 = mkSt ctx auth bound 0 (grammarDigest g0Bytes) False False
    st1 = mkSt ctx auth bound 0 (grammarDigest g1Bytes) False False
    stWalk = mkSt ctx auth bound 1 (walkDigest w0Bytes) False False
    stEmpty0 = mkSt ctxEmpty authEmpty boundEmpty 0 (grammarDigest gEmptyBytes) False False
    stEmptyWalk = mkSt ctxEmpty authEmpty boundEmpty 1 (walkDigest wEmptyBytes) False True
    stChunk0 = mkSt ctxChunk authChunk boundChunk 0 (grammarDigest gChunkBytes) False False
    stChunkWalk = mkSt ctxChunk authChunk boundChunk 1 (walkDigest wChunkBytes) False False

    gramRed i o op cp bud = Constr 1 [Constr 0 [I i, I o, op, B cp, I bud]]

    partialTx = stepTx tName [] st0 ownScript st1
    doneTx = stepTx tName [] st0 claimedScanHash stWalk

    cases =
      [ spend params "valid: partial certify (budget=1) -> Certifying, self" Accept partialTx (gramRed 0 0 opF8 g0Bytes 1)
      , spend params "valid: complete certify (budget=2) -> Walking, complete=False -> claimedScanHash" Accept doneTx (gramRed 0 0 opF8 g0Bytes 2)
      , spend params "valid: empty field 8 -> Walking, complete=True -> claimedScanHash" Accept (stepTx tName [] stEmpty0 claimedScanHash stEmptyWalk) (gramRed 0 0 opF8Empty gEmptyBytes 1)
      , spend params "valid: tier-3 certified chunked carriage" Accept (stepTx tName chunkRefs stChunk0 claimedScanHash stChunkWalk) (gramRed 0 0 opF8Chunk gChunkBytes 1)
      , spend params "budget=0 (echo state) refused" Reject (stepTx tName [] st0 ownScript st0) (gramRed 0 0 opF8 g0Bytes 0)
      , spend params "budget=17 (> 16) refused" Reject doneTx (gramRed 0 0 opF8 g0Bytes 17)
      , spend params "complete=True (echo state) refused" Reject (stepTx tName [] (mkSt ctx auth bound 0 (grammarDigest g0Bytes) False True) ownScript (mkSt ctx auth bound 0 (grammarDigest g0Bytes) False True)) (gramRed 0 0 opF8 g0Bytes 1)
      , spend params "found=True refused" Reject (stepTx tName [] (mkSt ctx auth bound 0 (grammarDigest g0Bytes) True False) claimedScanHash stWalk) (gramRed 0 0 opF8 g0Bytes 2)
      , spend params "partial certify routed to claimedScanHash refused" Reject (stepTx tName [] st0 claimedScanHash st1) (gramRed 0 0 opF8 g0Bytes 1)
      , spend params "complete certify routed to ownHash refused" Reject (stepTx tName [] st0 ownScript stWalk) (gramRed 0 0 opF8 g0Bytes 2)
      , spend params "ShapeOnly: ProgressArgsV1 extra trailing field" (ShapeOnly "only the 5 ProgressArgsV1 fields are read") doneTx (Constr 1 [Constr 0 [I 0, I 0, opF8, B g0Bytes, I 2, I 9]])
      ]
        <> continueCases "claimed_redeemer_grammar" params threadCs tName doneTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress claimedScanHash) tx) in gramRed i o opF8 g0Bytes 2)
        <> cancelCases claimedRedeemerGrammarParams tName (some st0)

-- =============================================================================
-- 11. claimed_redeemer_scan.main

claimedRedeemerScanTitle, claimedRedeemerScanElseTitle :: Text
claimedRedeemerScanTitle = "fraud_proofs/direct_script_derivation/claimed_redeemer_scan.main.spend"
claimedRedeemerScanElseTitle = "fraud_proofs/direct_script_derivation/claimed_redeemer_scan.main.else"

claimedRedeemerScanParams :: CurrencySymbol -> [Data]
claimedRedeemerScanParams thread = [B termHash, B (symbolBytes thread), B fpPolicy]

claimedRedeemerScanTests :: Ledger -> TestTree
claimedRedeemerScanTests ledger =
  testGroup
    "claimed_redeemer_scan"
    [ differentialPort ledger claimedRedeemerScanTitle cases
    , differentialPort ledger claimedRedeemerScanElseTitle (purposeCases params)
    ]
  where
    params = claimedRedeemerScanParams threadCs
    header = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
    tName = threadNameFor claimCat4 header

    -- 4 pointers: Spend(0,0), Mint(1,0), Observe(3,1), Receive(6,2) with long >19B item
    reds = [redeemerItem 0 0, longRedeemerItem 1 0, redeemerItem 3 1, redeemerItem 6 2]
    tf = mkTxFixture baseBody {bRedeemers = reds}
    tfChunk = mkTxFixture baseBody {bRedeemers = [chunkedRedeemerItem 0 0]}

    mkCtxFor t k i =
      let b = boundV1D (forcedSubject t.tfTxId "" (Just (reasonRedMissing k i))) t.tfCompactForced False preRootA
          c = coordD k i
          sel = selectionV1D b idxSample c (some (purposeV1D c hashA hashA))
       in (b, claimContextD (boundIndexD b idxSample) none leafTargetD, sourceSelectionV1D sel (some (sourceV1D 3 hashA)), c)

    (bRec, ctxRec, authRec, cRec) = mkCtxFor tf 3 2
    (bMiss, ctxMiss, authMiss, cMiss) = mkCtxFor tf 2 5
    (bChunk, ctxChunk, authChunk, cChunk) = mkCtxFor tfChunk 0 0

    opF8 = witnessOpening tf.tfCompactForced tf.tfWitnessSetData (inlineC (tf.tfFields !! 8))
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 8
    opF8Chunk = witnessOpening tfChunk.tfCompactForced tfChunk.tfWitnessSetData chunkCarriage

    w0 = walkCpAt tf.tfTxId 8 reds 0
    w2 = walkCpAt tf.tfTxId 8 reds 2
    w4 = walkCpAt tf.tfTxId 8 reds 4
    wChunk0 = walkCpAt tfChunk.tfTxId 8 [chunkedRedeemerItem 0 0] 0
    wChunk1 = walkCpAt tfChunk.tfTxId 8 [chunkedRedeemerItem 0 0] 1

    mkSt c a b fi ph cp coord found comp = claimedRedeemerScanD c (scanStateD a (pointerStateD (cursorD b fi ph cp) coord found comp))

    stRec0 = mkSt ctxRec authRec bRec 8 1 (walkDigest w0) cRec False False
    stRec2 = mkSt ctxRec authRec bRec 8 1 (walkDigest w2) cRec False False
    stRecDone = mkSt ctxRec authRec bRec 8 1 (walkDigest w4) cRec True True

    stMiss0 = mkSt ctxMiss authMiss bMiss 8 1 (walkDigest w0) cMiss False False
    stMissDone = mkSt ctxMiss authMiss bMiss 8 1 (walkDigest w4) cMiss False True

    stChunk0 = mkSt ctxChunk authChunk bChunk 8 1 (walkDigest wChunk0) cChunk False False
    stChunk1 = mkSt ctxChunk authChunk bChunk 8 1 (walkDigest wChunk1) cChunk True True

    scanRed i o op cp bud = Constr 1 [Constr 0 [Constr 0 [I i, I o, op, B cp, I bud]]]
    finishRed i o = Constr 1 [Constr 1 [I i, I o]]

    finAbsentTx = stepTx tName [] stMissDone termHash (finalStateD ctxMiss (predRedeemerAbsentD (decisionStateV1D authMiss True)))
    finPresentTx = stepTx tName [] stRecDone termHash (finalStateD ctxRec (predRedeemerPresentD (decisionStateV1D authRec False)))

    cases =
      [ spend params "valid Scan: partial page (budget=2, includes long >19B item) -> self" Accept (stepTx tName [] stRec0 ownScript stRec2) (scanRed 0 0 opF8 w0 2)
      , spend params "valid Scan: final page matches Receive(6, 2) -> found=True, complete=True -> self" Accept (stepTx tName [] stRec2 ownScript stRecDone) (scanRed 0 0 opF8 w2 2)
      , spend params "valid Scan: full walk no match -> found=False, complete=True -> self" Accept (stepTx tName [] stMiss0 ownScript stMissDone) (scanRed 0 0 opF8 w0 4)
      , spend params "valid Scan: tier-3 certified chunked carriage" Accept (stepTx tName chunkRefs stChunk0 ownScript stChunk1) (scanRed 0 0 opF8Chunk wChunk0 1)
      , spend params "Scan: budget=0 (echo state) refused" Reject (stepTx tName [] stRec0 ownScript stRec0) (scanRed 0 0 opF8 w0 0)
      , spend params "Scan: budget=17 (> 16) refused" Reject (stepTx tName [] stRec0 ownScript stRecDone) (scanRed 0 0 opF8 w0 17)
      , spend params "Scan: complete=True (echo state) refused" Reject (stepTx tName [] stRecDone ownScript stRecDone) (scanRed 0 0 opF8 w4 1)
      , spend params "Scan: wrong target hash (termHash) refused" Reject (stepTx tName [] stRec0 termHash stRec2) (scanRed 0 0 opF8 w0 2)
      , spend params "valid Finish: found=False -> RedeemerAbsent -> termHash" Accept finAbsentTx (finishRed 0 0)
      , spend params "valid Finish: found=True -> RedeemerPresent -> termHash" Accept finPresentTx (finishRed 0 0)
      , spend params "Finish: complete=False refused" Reject (stepTx tName [] stRec2 termHash (finalStateD ctxRec (predRedeemerAbsentD (decisionStateV1D authRec True)))) (finishRed 0 0)
      , spend params "Finish: cursor.phase=Certifying refused" Reject (stepTx tName [] (mkSt ctxMiss authMiss bMiss 8 0 (walkDigest w4) cMiss False True) termHash (finalStateD ctxMiss (predRedeemerAbsentD (decisionStateV1D authMiss True)))) (finishRed 0 0)
      , spend params "Finish: cursor.field_index=5 refused" Reject (stepTx tName [] (mkSt ctxMiss authMiss bMiss 5 1 (walkDigest w4) cMiss False True) termHash (finalStateD ctxMiss (predRedeemerAbsentD (decisionStateV1D authMiss True)))) (finishRed 0 0)
      , spend params "Finish: scan.coordinate != selection.coordinate refused" Reject (stepTx tName [] (mkSt ctxMiss authMiss bMiss 8 1 (walkDigest w4) cRec False True) termHash (finalStateD ctxMiss (predRedeemerAbsentD (decisionStateV1D authMiss True)))) (finishRed 0 0)
      , spend params "Finish: flipped claim tag (RedeemerPresent when found=False) refused" Reject (stepTx tName [] stMissDone termHash (finalStateD ctxMiss (predRedeemerPresentD (decisionStateV1D authMiss True)))) (finishRed 0 0)
      , spend params "Finish: wrong target hash (ownHash) refused" Reject (stepTx tName [] stMissDone ownScript (finalStateD ctxMiss (predRedeemerAbsentD (decisionStateV1D authMiss True)))) (finishRed 0 0)
      , spend params "ShapeOnly: Finish extra trailing field" (ShapeOnly "only input_index and output_index are read on Finish") finAbsentTx (Constr 1 [Constr 1 [I 0, I 0, I 9]])
      ]
        <> continueCases "claimed_redeemer_scan" params threadCs tName finAbsentTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress termHash) tx) in finishRed i o)
        <> cancelCases claimedRedeemerScanParams tName (some stMissDone)

-- =============================================================================
-- 12. claim_adjudicate.main

claimAdjudicateTitle, claimAdjudicateElseTitle :: Text
claimAdjudicateTitle = "fraud_proofs/direct_script_derivation/claim_adjudicate.main.spend"
claimAdjudicateElseTitle = "fraud_proofs/direct_script_derivation/claim_adjudicate.main.else"

claimAdjudicateParams :: CurrencySymbol -> [Data]
claimAdjudicateParams thread = [B termHash, B claimedGramHash, B (symbolBytes thread), B fpPolicy]

claimAdjudicateTests :: Ledger -> TestTree
claimAdjudicateTests ledger =
  testGroup
    "claim_adjudicate"
    [ differentialPort ledger claimAdjudicateTitle cases
    , differentialPort ledger claimAdjudicateElseTitle (purposeCases params)
    ]
  where
    params = claimAdjudicateParams threadCs
    header = headerDataFor emptyRoot 0 emptyRoot 0 10 44 155_381
    tName = threadNameFor claimCat4 header

    reds = [redeemerItem 0 0]
    tf = mkTxFixture baseBody {bRedeemers = reds}
    tfChunk = mkTxFixture baseBody {bRedeemers = [chunkedRedeemerItem 0 0]}

    -- Sources in MPF
    srcNativeA = sourceV1D 0 hashA
    srcV1A = sourceV1D 1 hashA
    srcV3A = sourceV1D 3 hashA
    srcMidgardA = sourceV1D 128 hashA
    srcV3B = sourceV1D 3 hashB

    idxNativeA = sourceIndexD (singleLeafRoot hashA (serialise srcNativeA)) 1
    idxV1A = sourceIndexD (singleLeafRoot hashA (serialise srcV1A)) 1
    idxV3A = sourceIndexD (singleLeafRoot hashA (serialise srcV3A)) 1
    idxMidgardA = sourceIndexD (singleLeafRoot hashA (serialise srcMidgardA)) 1
    idxOnlyB = sourceIndexD (singleLeafRoot hashB (serialise srcV3B)) 1
    proofAbsentA = nonMemberOfSingleLeaf (hashB, serialise srcV3B) hashA

    c0 = coordD 0 0
    purpA = purposeV1D c0 hashA hashA
    purpB = purposeV1D c0 hashB hashB

    mkBound t mReason = boundV1D (forcedSubject t.tfTxId "" mReason) t.tfCompactForced False preRootA

    bAcc = boundV1D (acceptedSubject tf.tfTxId) tf.tfCompactNormal False preRootA
    bSrcMiss = mkBound tf (Just (reasonSrcMissing 0 0))
    bRedMiss = mkBound tf (Just (reasonRedMissing 0 0))
    bUnused = mkBound tf (Just (reasonUnusedRed 0))
    bRedMissChunk = mkBound tfChunk (Just (reasonRedMissing 0 0))

    -- Observed decisions for Resolve arm
    mkObs b idx srcOpt redMiss =
      let sel = selectionV1D b idx c0 (some purpA)
          auth = sourceSelectionV1D sel srcOpt
       in (auth, decisionStateV1D auth redMiss)

    (authRedNone, obsRedNone) = mkObs bRedMiss idxOnlyB none True
    (_, obsRedAbsent) = mkObs bRedMiss idxV3A (some srcV3A) True
    (_, obsRedPresent) = mkObs bRedMiss idxV3A (some srcV3A) False
    (authSrcNone, obsSrcNone) = mkObs bSrcMiss idxOnlyB none True
    (authSrcSome, obsSrcSome) = mkObs bSrcMiss idxV3A (some srcV3A) False

    -- Contexts
    ctxAcc = claimContextD (boundIndexD bAcc idxOnlyB) none leafTargetD
    ctxRedObsNone = claimContextD (boundIndexD bRedMiss idxOnlyB) (some obsRedNone) leafTargetD
    ctxRedObsAbs = claimContextD (boundIndexD bRedMiss idxV3A) (some obsRedAbsent) leafTargetD
    ctxRedObsPres = claimContextD (boundIndexD bRedMiss idxV3A) (some obsRedPresent) leafTargetD
    ctxSrcObsNone = claimContextD (boundIndexD bSrcMiss idxOnlyB) (some obsSrcNone) leafTargetD
    ctxSrcObsSome = claimContextD (boundIndexD bSrcMiss idxV3A) (some obsSrcSome) leafTargetD
    ctxUnusedObs = claimContextD (boundIndexD bUnused idxV3A) (some obsSrcSome) leafTargetD

    -- Lookup contexts
    ctxPtrAbsent = claimContextD (boundIndexD bAcc idxOnlyB) none (ptrTargetD 0 c0)
    ctxPtrNative = claimContextD (boundIndexD bAcc idxNativeA) none (ptrTargetD 0 c0)
    ctxPtrV3 = claimContextD (boundIndexD bAcc idxV3A) none (ptrTargetD 0 c0)
    ctxPtrV1 = claimContextD (boundIndexD bAcc idxV1A) none (ptrTargetD 0 c0)

    ctxLeafSrcAbsent = claimContextD (boundIndexD bSrcMiss idxOnlyB) none leafTargetD
    ctxLeafSrcV3 = claimContextD (boundIndexD bSrcMiss idxV3A) none leafTargetD
    ctxLeafSrcNative = claimContextD (boundIndexD bSrcMiss idxNativeA) none leafTargetD

    ctxLeafRedAbsent = claimContextD (boundIndexD bRedMiss idxOnlyB) none leafTargetD
    ctxLeafRedNative = claimContextD (boundIndexD bRedMiss idxNativeA) none leafTargetD
    ctxLeafRedV3 = claimContextD (boundIndexD bRedMiss idxV3A) none leafTargetD
    ctxLeafRedMidgard = claimContextD (boundIndexD bRedMiss idxMidgardA) none leafTargetD
    ctxLeafRedV1 = claimContextD (boundIndexD bRedMiss idxV1A) none leafTargetD
    ctxLeafRedChunk = claimContextD (boundIndexD bRedMissChunk idxV3A) none leafTargetD

    -- Expected authenticated SourceSelectionV1 for Lookup / LookupScan
    authFor b idx srcOpt = sourceSelectionV1D (selectionV1D b idx c0 (some purpA)) srcOpt

    -- Field 8 openings & expected initial ClaimedRedeemerScanV1
    opF8 = witnessOpening tf.tfCompactForced tf.tfWitnessSetData (inlineC (tf.tfFields !! 8))
    g8_0 = grammarDigest (grammarCpAt tf.tfTxId 8 reds 0)
    (chunkRefs, chunkCarriage) = fixtureChunkedRefs tfChunk 8
    opF8Chunk = witnessOpening tfChunk.tfCompactForced tfChunk.tfWitnessSetData chunkCarriage
    g8Chunk_0 = grammarDigest (grammarCpAt tfChunk.tfTxId 8 [chunkedRedeemerItem 0 0] 0)

    initScanOut ctx b idx src gDigest =
      claimedRedeemerScanD ctx (scanStateD (authFor b idx (some src)) (pointerStateD (cursorD b 8 0 gDigest) c0 False False))

    -- Redeemers
    resolveRed i o = Constr 1 [Constr 0 [I i, I o]]
    lookupRed i o srcOpt prf = Constr 1 [Constr 1 [I i, I o, srcOpt, prf]]
    lookupScanRed i o srcOpt prf op = Constr 1 [Constr 2 [I i, I o, srcOpt, prf, op]]

    -- Base txs
    resNotReqTx = stepTx tName [] (claimPurposeStateD ctxAcc factNotRequiredD) termHash (finalStateD ctxAcc predNotRequiredD)
    lookupV3Tx = stepTx tName [] (claimPurposeStateD ctxLeafSrcV3 (factExistingD purpA)) termHash (finalStateD ctxLeafSrcV3 (predSourcePresentD (authFor bSrcMiss idxV3A (some srcV3A))))
    lookupScanV3Tx = stepTx tName [] (claimPurposeStateD ctxLeafRedV3 (factExistingD purpA)) claimedGramHash (initScanOut ctxLeafRedV3 bRedMiss idxV3A srcV3A g8_0)

    -- Malformed Option<SourceV1> shapes (strict check)
    badNoneExtra = Constr 1 [I 9]
    badSomeExtra = Constr 0 [srcV3A, I 9]
    badSrcTag = Constr 1 [I 6, I 0, B "\x00", I 3, B hashA, I 8, B rootA]
    badSrcShort = Constr 0 [I 6, I 0, B "\x00", I 3, B hashA, I 8]
    badSrcLong = Constr 0 [I 6, I 0, B "\x00", I 3, B hashA, I 8, B rootA, I 9]
    badSrcFieldType = Constr 0 [B "x", I 0, B "\x00", I 3, B hashA, I 8, B rootA]

    cases =
      [ -- Arm 0: Resolve
        spend params "valid Resolve: NotRequired -> NotRequired" Accept resNotReqTx (resolveRed 0 0)
      , spend params "valid Resolve: ImpossiblePurpose -> ImpossiblePurpose" Accept (stepTx tName [] (claimPurposeStateD ctxAcc (factImpossibleD c0)) termHash (finalStateD ctxAcc (predImpossibleD c0))) (resolveRed 0 0)
      , spend params "valid Resolve: ExistingPurpose + RedeemerMissing + source=None -> SourceAbsent" Accept (stepTx tName [] (claimPurposeStateD ctxRedObsNone (factExistingD purpA)) termHash (finalStateD ctxRedObsNone (predSourceAbsentD authRedNone))) (resolveRed 0 0)
      , spend params "valid Resolve: ExistingPurpose + RedeemerMissing + redeemer_missing=True -> RedeemerAbsent" Accept (stepTx tName [] (claimPurposeStateD ctxRedObsAbs (factExistingD purpA)) termHash (finalStateD ctxRedObsAbs (predRedeemerAbsentD obsRedAbsent))) (resolveRed 0 0)
      , spend params "valid Resolve: ExistingPurpose + RedeemerMissing + redeemer_missing=False -> RedeemerPresent" Accept (stepTx tName [] (claimPurposeStateD ctxRedObsPres (factExistingD purpA)) termHash (finalStateD ctxRedObsPres (predRedeemerPresentD obsRedPresent))) (resolveRed 0 0)
      , spend params "valid Resolve: ExistingPurpose + ScriptSourceMissing + source=None -> SourceAbsent" Accept (stepTx tName [] (claimPurposeStateD ctxSrcObsNone (factExistingD purpA)) termHash (finalStateD ctxSrcObsNone (predSourceAbsentD authSrcNone))) (resolveRed 0 0)
      , spend params "valid Resolve: ExistingPurpose + ScriptSourceMissing + source=Some -> SourcePresent" Accept (stepTx tName [] (claimPurposeStateD ctxSrcObsSome (factExistingD purpA)) termHash (finalStateD ctxSrcObsSome (predSourcePresentD authSrcSome))) (resolveRed 0 0)
      , spend params "Resolve: ExistingPurpose with observed=None refused" Reject (stepTx tName [] (claimPurposeStateD ctxLeafSrcV3 (factExistingD purpA)) termHash (finalStateD ctxLeafSrcV3 (predSourcePresentD authSrcSome))) (resolveRed 0 0)
      , spend params "Resolve: ExistingPurpose with observed purpose mismatch refused" Reject (stepTx tName [] (claimPurposeStateD ctxSrcObsSome (factExistingD purpB)) termHash (finalStateD ctxSrcObsSome (predSourcePresentD authSrcSome))) (resolveRed 0 0)
      , spend params "Resolve: ExistingPurpose with non-31/32 leaf reason (UnusedRedeemer) refused" Reject (stepTx tName [] (claimPurposeStateD ctxUnusedObs (factExistingD purpA)) termHash (finalStateD ctxUnusedObs (predSourcePresentD authSrcSome))) (resolveRed 0 0)
      , spend params "Resolve: wrong target hash (claimedGramHash) refused" Reject (stepTx tName [] (claimPurposeStateD ctxAcc factNotRequiredD) claimedGramHash (finalStateD ctxAcc predNotRequiredD)) (resolveRed 0 0)
      , -- Arm 1: Lookup
        spend params "valid Lookup: RedeemerPointer + None -> SourceAbsent" Accept (stepTx tName [] (claimPurposeStateD ctxPtrAbsent (factExistingD purpA)) termHash (finalStateD ctxPtrAbsent (predSourceAbsentD (authFor bAcc idxOnlyB none)))) (lookupRed 0 0 none proofAbsentA)
      , spend params "valid Lookup: RedeemerPointer + Native(0) -> NativeSource" Accept (stepTx tName [] (claimPurposeStateD ctxPtrNative (factExistingD purpA)) termHash (finalStateD ctxPtrNative (predNativeSourceD (authFor bAcc idxNativeA (some srcNativeA))))) (lookupRed 0 0 (some srcNativeA) (List []))
      , spend params "valid Lookup: RedeemerPointer + PlutusV3(3) -> SourcePresent" Accept (stepTx tName [] (claimPurposeStateD ctxPtrV3 (factExistingD purpA)) termHash (finalStateD ctxPtrV3 (predSourcePresentD (authFor bAcc idxV3A (some srcV3A))))) (lookupRed 0 0 (some srcV3A) (List []))
      , spend params "valid Lookup: RedeemerPointer + PlutusV1(1) -> SourcePresent" Accept (stepTx tName [] (claimPurposeStateD ctxPtrV1 (factExistingD purpA)) termHash (finalStateD ctxPtrV1 (predSourcePresentD (authFor bAcc idxV1A (some srcV1A))))) (lookupRed 0 0 (some srcV1A) (List []))
      , spend params "valid Lookup: LeafPurpose + ScriptSourceMissing + None -> SourceAbsent" Accept (stepTx tName [] (claimPurposeStateD ctxLeafSrcAbsent (factExistingD purpA)) termHash (finalStateD ctxLeafSrcAbsent (predSourceAbsentD (authFor bSrcMiss idxOnlyB none)))) (lookupRed 0 0 none proofAbsentA)
      , spend params "valid Lookup: LeafPurpose + ScriptSourceMissing + PlutusV3(3) -> SourcePresent" Accept lookupV3Tx (lookupRed 0 0 (some srcV3A) (List []))
      , spend params "valid Lookup: LeafPurpose + ScriptSourceMissing + Native(0) -> SourcePresent" Accept (stepTx tName [] (claimPurposeStateD ctxLeafSrcNative (factExistingD purpA)) termHash (finalStateD ctxLeafSrcNative (predSourcePresentD (authFor bSrcMiss idxNativeA (some srcNativeA))))) (lookupRed 0 0 (some srcNativeA) (List []))
      , spend params "valid Lookup: LeafPurpose + RedeemerMissing + None -> SourceAbsent" Accept (stepTx tName [] (claimPurposeStateD ctxLeafRedAbsent (factExistingD purpA)) termHash (finalStateD ctxLeafRedAbsent (predSourceAbsentD (authFor bRedMiss idxOnlyB none)))) (lookupRed 0 0 none proofAbsentA)
      , spend params "valid Lookup: LeafPurpose + RedeemerMissing + Native(0) -> NativeSource" Accept (stepTx tName [] (claimPurposeStateD ctxLeafRedNative (factExistingD purpA)) termHash (finalStateD ctxLeafRedNative (predNativeSourceD (authFor bRedMiss idxNativeA (some srcNativeA))))) (lookupRed 0 0 (some srcNativeA) (List []))
      , spend params "Lookup: LeafPurpose + RedeemerMissing + PlutusV3(3) refused (must use LookupScan)" Reject (stepTx tName [] (claimPurposeStateD ctxLeafRedV3 (factExistingD purpA)) termHash (finalStateD ctxLeafRedV3 (predSourcePresentD (authFor bRedMiss idxV3A (some srcV3A))))) (lookupRed 0 0 (some srcV3A) (List []))
      , spend params "Lookup: LeafPurpose + RedeemerMissing + MidgardV1(128) refused" Reject (stepTx tName [] (claimPurposeStateD ctxLeafRedMidgard (factExistingD purpA)) termHash (finalStateD ctxLeafRedMidgard (predSourcePresentD (authFor bRedMiss idxMidgardA (some srcMidgardA))))) (lookupRed 0 0 (some srcMidgardA) (List []))
      , spend params "Lookup: LeafPurpose + non-31/32 reason (UnusedRedeemer) with None refused" Reject (stepTx tName [] (claimPurposeStateD (claimContextD (boundIndexD bUnused idxOnlyB) none leafTargetD) (factExistingD purpA)) termHash (finalStateD (claimContextD (boundIndexD bUnused idxOnlyB) none leafTargetD) (predSourceAbsentD (authFor bUnused idxOnlyB none)))) (lookupRed 0 0 none proofAbsentA)
      , spend params "Lookup: purpose=NotRequired refused" Reject (stepTx tName [] (claimPurposeStateD ctxLeafSrcAbsent factNotRequiredD) termHash (finalStateD ctxLeafSrcAbsent predNotRequiredD)) (lookupRed 0 0 none proofAbsentA)
      , spend params "Lookup: bad MPF proof refused" Reject lookupV3Tx (lookupRed 0 0 (some srcV3A) proofAbsentA)
      , spend params "Lookup: mismatched source.script_hash refused" Reject (stepTx tName [] (claimPurposeStateD ctxLeafSrcAbsent (factExistingD purpA)) termHash (finalStateD ctxLeafSrcAbsent (predSourcePresentD (authFor bSrcMiss idxOnlyB (some srcV3B))))) (lookupRed 0 0 (some srcV3B) (List []))
      , spend params "Lookup: invalid purpose coordinate refused" Reject (stepTx tName [] (claimPurposeStateD ctxLeafSrcV3 (factExistingD (purposeV1D (coordD 4 0) hashA hashA))) termHash (finalStateD ctxLeafSrcV3 (predSourcePresentD (authFor bSrcMiss idxV3A (some srcV3A))))) (lookupRed 0 0 (some srcV3A) (List []))
      , spend params "Lookup: strict Option<SourceV1> None with extra field refused" Reject (stepTx tName [] (claimPurposeStateD ctxPtrAbsent (factExistingD purpA)) termHash (finalStateD ctxPtrAbsent (predSourceAbsentD (authFor bAcc idxOnlyB none)))) (lookupRed 0 0 badNoneExtra proofAbsentA)
      , spend params "Lookup: strict Option<SourceV1> Some with extra field refused" Reject lookupV3Tx (lookupRed 0 0 badSomeExtra (List []))
      , spend params "Lookup: strict SourceV1 bad tag refused" Reject lookupV3Tx (lookupRed 0 0 (some badSrcTag) (List []))
      , spend params "Lookup: strict SourceV1 missing field refused" Reject lookupV3Tx (lookupRed 0 0 (some badSrcShort) (List []))
      , spend params "Lookup: strict SourceV1 extra field refused" Reject lookupV3Tx (lookupRed 0 0 (some badSrcLong) (List []))
      , spend params "Lookup: strict SourceV1 wrong field type refused" Reject lookupV3Tx (lookupRed 0 0 (some badSrcFieldType) (List []))
      , -- Arm 2: LookupScan
        spend params "valid LookupScan: RedeemerMissing + PlutusV3(3) -> ClaimedRedeemerScanV1 -> claimedGramHash" Accept lookupScanV3Tx (lookupScanRed 0 0 (some srcV3A) (List []) opF8)
      , spend params "valid LookupScan: RedeemerMissing + MidgardV1(128) -> claimedGramHash" Accept (stepTx tName [] (claimPurposeStateD ctxLeafRedMidgard (factExistingD purpA)) claimedGramHash (initScanOut ctxLeafRedMidgard bRedMiss idxMidgardA srcMidgardA g8_0)) (lookupScanRed 0 0 (some srcMidgardA) (List []) opF8)
      , spend params "valid LookupScan: tier-3 certified chunked field-8 carriage" Accept (stepTx tName chunkRefs (claimPurposeStateD ctxLeafRedChunk (factExistingD purpA)) claimedGramHash (initScanOut ctxLeafRedChunk bRedMissChunk idxV3A srcV3A g8Chunk_0)) (lookupScanRed 0 0 (some srcV3A) (List []) opF8Chunk)
      , spend params "LookupScan: source=None refused" Reject (stepTx tName [] (claimPurposeStateD ctxLeafRedAbsent (factExistingD purpA)) claimedGramHash (initScanOut ctxLeafRedAbsent bRedMiss idxOnlyB srcV3A g8_0)) (lookupScanRed 0 0 none proofAbsentA opF8)
      , spend params "LookupScan: Native(0) source refused" Reject (stepTx tName [] (claimPurposeStateD ctxLeafRedNative (factExistingD purpA)) claimedGramHash (initScanOut ctxLeafRedNative bRedMiss idxNativeA srcNativeA g8_0)) (lookupScanRed 0 0 (some srcNativeA) (List []) opF8)
      , spend params "LookupScan: PlutusV1(1) source refused" Reject (stepTx tName [] (claimPurposeStateD ctxLeafRedV1 (factExistingD purpA)) claimedGramHash (initScanOut ctxLeafRedV1 bRedMiss idxV1A srcV1A g8_0)) (lookupScanRed 0 0 (some srcV1A) (List []) opF8)
      , spend params "LookupScan: ScriptSourceMissing (31) leaf reason refused" Reject (stepTx tName [] (claimPurposeStateD ctxLeafSrcV3 (factExistingD purpA)) claimedGramHash (initScanOut ctxLeafSrcV3 bSrcMiss idxV3A srcV3A g8_0)) (lookupScanRed 0 0 (some srcV3A) (List []) opF8)
      , spend params "LookupScan: strict SourceV1 bad shape refused" Reject lookupScanV3Tx (lookupScanRed 0 0 (some badSrcLong) (List []) opF8)
      , spend params "LookupScan: wrong target hash (termHash) refused" Reject (stepTx tName [] (claimPurposeStateD ctxLeafRedV3 (factExistingD purpA)) termHash (initScanOut ctxLeafRedV3 bRedMiss idxV3A srcV3A g8_0)) (lookupScanRed 0 0 (some srcV3A) (List []) opF8)
      , spend params "ShapeOnly: Resolve extra trailing field" (ShapeOnly "only input_index and output_index are read on Resolve") resNotReqTx (Constr 1 [Constr 0 [I 0, I 0, I 9]])
      ]
        <> continueCases "claim_adjudicate" params threadCs tName resNotReqTx (\edit tx -> let (i, o) = edit (inputAt tx, outputAtAddr (scriptAddress termHash) tx) in resolveRed i o)
        <> cancelCases claimAdjudicateParams tName (some (claimPurposeStateD ctxAcc factNotRequiredD))
