{-# LANGUAGE DuplicateRecordFields #-}

{- | Wave-1.5 single-party adversarial worst-case ExUnits & L1 tx-size matrix
covering all 14 Slice-1 fault-proof families:

1.  @min_fee@
2.  @network_id@
3.  @min_ada@
4.  @invalid_range@
5.  @transaction_output_non_canonical@
6.  @resolved_output_non_canonical@
7.  @da_hash_preimage@
8.  @canonical_decodability@
9.  @committed_field_shape@
10. @field_item_width_illegal@
11. @field_preimage_length_mismatch@
12. @zero_input@
13. @l2_tx_mistag@
14. @mpf_chunked_proof@
-}
module AdversarialMatrix.Slice1 (tests) where

import AdversarialMatrix.Common (
  ScriptRun (..),
  blake256,
  mkBranch64Neighbors,
  mkBranch64Root,
  mkBranch64StepChunks,
  runMatrixCase,
 )
import Data.Bits (complement, rotateR, shiftL, shiftR, testBit, xor, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex)
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.Word (Word64, Word8)
import Kernels.LedgerOutput.Model (
  Desc (..),
  Summary (..),
  chunkHash,
  encodeDesc,
  frontierCommitment,
  itemCommitment,
  pathOf,
  peaksOf,
 )
import Kernels.NativeTxSupport (
  arrayHeader,
  be,
  encItem,
  grammarCheckpoint,
  grammarDigest,
  split,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.MinAda (minAdaTxYieldRole)
import Midgard.FaultProof.TransactionOutputNonCanonical (
  outcomeCanonical,
  outcomeNonCanonical,
  outcomeScanning,
  scanChunkBytes,
 )
import Midgard.Lib.Blake2bTrace (initialChaining256)
import Midgard.Lib.CanonicalPlutusData (emptyStackRoot)
import Midgard.Lib.NativeTx.FieldAccess (fieldPreimageCertificateAssetName)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Tx
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  inline,
  none,
  ownRef,
  refAt,
  roles,
  some,
  stepDatum,
  wallet,
 )
import Validators.FaultProofs.SubjectFixture

-- Shared script & context helpers ---------------------------------------------

chunkCred :: Credential
chunkCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))

chunkPurpose :: ScriptPurpose
chunkPurpose = Rewarding chunkCred

fraudProofMintParams :: [Data]
fraudProofMintParams = [B (symbolBytes roles.threadPolicy)]

step03Hash, step03DatumHash, step04DatumHash, step04Hash, authPolicy, yieldScriptHash :: ByteString
step03Hash = scanHash
step03DatumHash = hash28 0x56
step04DatumHash = hash28 0x57
step04Hash = terminalHash
authPolicy = hash28 0x35
yieldScriptHash = hash28 0xab

yieldCred :: Credential
yieldCred = ScriptCredential (ScriptHash (toBuiltin yieldScriptHash))

yieldRef :: TxOutRef
yieldRef = refAt 0x64 0

-- | Attach spend redeemer and run single spend validator (plus optional co-executors).
spendTxWith :: Tx -> Data -> Tx
spendTxWith tx spendRed = tx {redeemers = (Spending ownRef, spendRed) : tx.redeemers}

spendRun :: Text -> [Data] -> Tx -> ScriptRun
spendRun title params txFull = ScriptRun title params (spendingContext txFull ownRef)

chunkVerifyRun :: Tx -> ScriptRun
chunkVerifyRun txFull = ScriptRun "mpf_chunked_verify.verify.withdraw" [] (rewardingContext txFull chunkCred)

fraudMintRun :: Tx -> ScriptRun
fraudMintRun txFull = ScriptRun "fraud_proof.mint.mint" fraudProofMintParams (mintingContext txFull roles.proofPolicy)

-- | Build 4 published MpfProofChunk reference inputs for a 64-depth all-Branch proof.
mpfChunkRefs :: Int -> ([ByteString], [TxOutRef], [TxInInfo])
mpfChunkRefs seed =
  let neighs = mkBranch64Neighbors seed
      chunks = mkBranch64StepChunks neighs
      refs = [refAt 0x63 n | n <- [0 .. 3 :: Integer]]
      ins = zipWith (\r d -> TxInInfo r (TxOut wallet (adaValue 2_000_000) (inline d) Nothing)) refs chunks
   in (neighs, refs, ins)

-- | Build an @AcceptedSource@ step-01 tx + @PublishedChunkInclusion@ with a real
-- 64-depth all-Branch MPF verified by co-executing @mpf_chunked_verify.verify.withdraw@.
accepted64Tx ::
  [Word8] ->
  Int ->
  TxFixture ->
  Data ->
  Data ->
  (Tx, Data, ByteString)
accepted64Tx cat4 seed tf inState outState =
  let (neighs, cRefs, cIns) = mpfChunkRefs seed
      txRoot = mkBranch64Root tf.tfTxId tf.tfNormalSource neighs
      hdr = headerDataFor txRoot 1 emptyRoot 0
      name = threadNameFor cat4 hdr
      baseRefs = [hubRefIn, blockRefIn hdr] <> cIns
      tx0 =
        emptyTx
          { inputs = [threadIn name (stepDatum inState)]
          , referenceInputs = baseRefs
          , outputs = [nextOut nextHash name (stepDatum (some outState))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          }
      idxList = List [I (refAtIdx tx0 r) | r <- cRefs]
      claim = Constr 0 [Constr 0 [], B txRoot, B tf.tfTxId, B (blake256 tf.tfNormalSource), idxList]
      tx = tx0 {redeemers = [(chunkPurpose, claim)]}
      incl =
        Constr
          1
          [ Constr
              0
              [ I (inputAt tx)
              , I (outputAtAddr (scriptAddress nextHash) tx)
              , I (refAtIdx tx hubRef)
              , I (refAtIdx tx blockRef)
              , B tf.tfTxId
              , B tf.tfNormalSource
              , B txRoot
              , idxList
              ]
          ]
   in (tx, incl, txRoot)

-- | Build a 64-depth all-Branch inline MPF forced membership witness (for @popenForcedSubjectV1@).
forced64Membership :: Int -> Data -> Data -> (ByteString, Data)
forced64Membership seed keyD leafD =
  let neighs = mkBranch64Neighbors seed
      fRoot = mkBranch64Root (serialise keyD) (serialise leafD) neighs
      steps = List [Constr 0 [I 0, B n] | n <- neighs]
   in (fRoot, Constr 0 [B fRoot, keyD, leafD, steps])

-- | Build Tier-3 certificate + raw chunk reference inputs for any field preimage (> 15,148 B).
tier3FieldRefs :: Word8 -> ByteString -> Integer -> ByteString -> (TxOutRef, [TxOutRef], [TxInInfo])
tier3FieldRefs salt tid fIdx preimage =
  let chunks = split preimage
      cRef = refAt salt 0
      chRefs = [refAt (salt + 1) n | (n, _) <- zip [0 ..] chunks]
      cDat =
        Constr
          0
          [ B (hash28 0x66)
          , B tid
          , I fIdx
          , B (blake256 preimage)
          , I (toInteger (BS.length preimage))
          , List (B . blake256 <$> chunks)
          ]
      cIn =
        TxInInfo
          cRef
          (TxOut (scriptAddress fpPolicy) (value 2_000_000 [(cs fpPolicy, tn fieldPreimageCertificateAssetName, 1)]) (inline cDat) Nothing)
      chIns = zipWith (\r c -> TxInInfo r (TxOut wallet (adaValue 2_000_000) (inline (B c)) Nothing)) chRefs chunks
   in (cRef, chRefs, cIn : chIns)

tier3Carriage :: Tx -> TxOutRef -> [TxOutRef] -> Data
tier3Carriage tx cRef chRefs = Constr 2 [I (refAtIdx tx cRef), List [I (refAtIdx tx r) | r <- chRefs]]

-- | Non-membership root for 64 all-Branch steps ending at @nullHash@ (32 zero bytes).
mkBranch64NonMemRoot :: ByteString -> [ByteString] -> ByteString
mkBranch64NonMemRoot keyBytes neighs =
  let path = blake256 keyBytes
      nibbleAt idx =
        let b = fromIntegral (BS.index path (idx `div` 2)) :: Int
         in if even idx then b `div` 16 else b `mod` 16
      side bit x sib = if bit then blake256 (sib <> x) else blake256 (x <> sib)
      merkle16 nib node n128 =
        let s8 = BS.take 32 n128
            s4 = BS.take 32 (BS.drop 32 n128)
            s2 = BS.take 32 (BS.drop 64 n128)
            s1 = BS.drop 96 n128
            p = side (testBit nib 0) node s1
            f = side (testBit nib 1) p s2
            e = side (testBit nib 2) f s4
         in side (testBit nib 3) e s8
      stepAt cur (idx, n128) = blake256 (merkle16 (nibbleAt idx) cur n128)
   in foldl stepAt (BS.replicate 32 0) (reverse (zip [0 .. 63 :: Int] neighs))

-- | Pure Haskell Blake2b-256 block compressor (matches @Midgard.Lib.Blake2bTrace@).
blake2bIv :: [Word64]
blake2bIv =
  [ 0x6a09e667f3bcc908
  , 0xbb67ae8584caa73b
  , 0x3c6ef372fe94f82b
  , 0xa54ff53a5f1d36f1
  , 0x510e527fade682d1
  , 0x9b05688c2b3e6c1f
  , 0x1f83d9abfb41bd6b
  , 0x5be0cd19137e2179
  ]

blake2bSigma :: [[Int]]
blake2bSigma =
  [ [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]
  , [14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3]
  , [11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4]
  , [7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8]
  , [9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13]
  , [2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9]
  , [12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11]
  , [13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10]
  , [6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5]
  , [10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0]
  ]

advanceBlake2b256 :: ByteString -> Integer -> Integer -> ByteString -> (ByteString, Integer)
advanceBlake2b256 cv0 cur0 totalLen batch = go 0 cur0 cv0
  where
    batchLen = BS.length batch
    getW64LE bs off = foldr (\i acc -> (acc `shiftL` 8) .|. fromIntegral (BS.index bs (off + i))) (0 :: Word64) [0 .. 7]
    putW64LE w = BS.pack [fromIntegral (w `shiftR` (8 * i)) | i <- [0 .. 7]]
    gMix a b c d x y =
      let a1 = a + b + x
          d1 = rotateR (d `xor` a1) 32
          c1 = c + d1
          b1 = rotateR (b `xor` c1) 24
          a2 = a1 + b1 + y
          d2 = rotateR (d1 `xor` a2) 16
          c2 = c1 + d2
          b2 = rotateR (b1 `xor` c2) 63
       in (a2, b2, c2, d2)
    compressBlock cv blk compressed isFinal =
      let h = [getW64LE cv (8 * i) | i <- [0 .. 7]]
          m = [getW64LE blk (8 * i) | i <- [0 .. 15]]
          tLo = fromIntegral compressed :: Word64
          tHi = fromIntegral (compressed `shiftR` 64) :: Word64
          vInit =
            ( h !! 0, h !! 1, h !! 2, h !! 3
            , h !! 4, h !! 5, h !! 6, h !! 7
            , blake2bIv !! 0, blake2bIv !! 1, blake2bIv !! 2, blake2bIv !! 3
            , (blake2bIv !! 4) `xor` tLo
            , (blake2bIv !! 5) `xor` tHi
            , if isFinal then complement (blake2bIv !! 6) else blake2bIv !! 6
            , blake2bIv !! 7
            )
          stepRound (v0, v1, v2, v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13, v14, v15) r =
            let s = blake2bSigma !! (r `mod` 10)
                mi i = m !! (s !! i)
                (a0, b0, c0, d0) = gMix v0 v4 v8 v12 (mi 0) (mi 1)
                (a1, b1, c1, d1) = gMix v1 v5 v9 v13 (mi 2) (mi 3)
                (a2, b2, c2, d2) = gMix v2 v6 v10 v14 (mi 4) (mi 5)
                (a3, b3, c3, d3) = gMix v3 v7 v11 v15 (mi 6) (mi 7)
                (e0, f5, g10, h15) = gMix a0 b1 c2 d3 (mi 8) (mi 9)
                (e1, f6, g11, h12) = gMix a1 b2 c3 d0 (mi 10) (mi 11)
                (e2, f7, g8, h13) = gMix a2 b3 c0 d1 (mi 12) (mi 13)
                (e3, f4, g9, h14) = gMix a3 b0 c1 d2 (mi 14) (mi 15)
             in (e0, e1, e2, e3, f4, f5, f6, f7, g8, g9, g10, g11, h12, h13, h14, h15)
          (w0, w1, w2, w3, w4, w5, w6, w7, w8, w9, w10, w11, w12, w13, w14, w15) =
            foldl stepRound vInit [0 .. 11]
       in mconcat [putW64LE (hi `xor` lo `xor` hiW) | (hi, lo, hiW) <- zip3 h [w0, w1, w2, w3, w4, w5, w6, w7] [w8, w9, w10, w11, w12, w13, w14, w15]]
    go off cur cv
      | off == batchLen = (cv, cur)
      | cur + 128 < totalLen =
          let blk = BS.take 128 (BS.drop off batch)
              cv' = compressBlock cv blk (cur + 128) False
           in go (off + 128) (cur + 128) cv'
      | otherwise =
          let remBs = BS.drop off batch
              padded = remBs <> BS.replicate (128 - BS.length remBs) 0
              cv' = compressBlock cv padded totalLen True
           in (cv', totalLen)

-- Canonical 16,384 B / 1,200-asset output & scan control ----------------------

canonicalAddr :: ByteString
canonicalAddr = hex "6011111111111111111111111111111111111111111111111111111111"

pol0 :: ByteString
pol0 = bytes 28 0x11

assetRawEntry :: Int -> ByteString
assetRawEntry i = "\x42" <> be 2 (toInteger i) <> "\x01"

assetLeafHash :: Int -> ByteString
assetLeafHash i = blake256 ("MidgardLedgerOutputAssetLeafV1\x83\x58\x1c" <> pol0 <> assetRawEntry i)

assetLeaves1200 :: [ByteString]
assetLeaves1200 = assetLeafHash <$> [0 .. 1199]

-- | 11,506 B canonical Plutus Data indefinite list datum.
datum11506 :: ByteString
datum11506 = "\x9f" <> BS.replicate 11_504 0x00 <> "\xff"

-- | Exact 16,384 B canonical ledger output carrying 1,200 distinct ascending assets
-- (valueSize = 4,840 <= 5,000) and an 11,506 B multi-chunk inline datum (5 chunks).
out16k1200 :: ByteString
out16k1200 =
  "\xa3\x00\x58\x1d"
    <> canonicalAddr
    <> "\x01\x82\x1a\x00\x4c\x4b\x40\xa1\x58\x1c"
    <> pol0
    <> "\xb9\x04\xb0"
    <> mconcat (assetRawEntry <$> [0 .. 1199])
    <> "\x02\x59"
    <> be 2 11_506
    <> datum11506

-- | Same 16,384 B / 1,200-asset output with network_id = 1 (foreign on preprod).
out16k1200Net1 :: ByteString
out16k1200Net1 = BS.take 4 out16k1200 <> "\x61" <> BS.drop 5 out16k1200

-- | Same 16,384 B length with non-minimal map header 0xb8 0x03 (non-canonical).
out16kMalformed :: ByteString
out16kMalformed = "\xb8\x03" <> BS.take 16_382 (BS.drop 1 out16k1200)

-- | Exact 16,377 B canonical output so @fieldOf [out16k1200, out16kPad]@ == 32,768 B.
out16kPad :: ByteString
out16kPad =
  "\xa3\x00\x58\x1d"
    <> canonicalAddr
    <> "\x01\x82\x1a\x00\x4c\x4b\x40\xa0\x02\x59"
    <> be 2 16_332
    <> "\x9f"
    <> BS.replicate 16_330 0x00
    <> "\xff"

-- | Exact 32,768 B Tier-3 field-2 fixtures.
txTier3Out32k, txTier3OutForeign, txTier3OutNonCanon :: TxFixture
txTier3Out32k = mkTxFixture baseBody {bOutputs = [out16k1200, out16kPad]}
txTier3OutForeign = mkTxFixture baseBody {bOutputs = [out16k1200Net1, out16kPad]}
txTier3OutNonCanon = mkTxFixture baseBody {bOutputs = [out16k1200, "\xff" <> BS.replicate 16_376 0x00]}

-- | 360 minimal net-0 outputs (15,483 B Tier-3) for @network_id/forced_scan@ max 64-output batch.
txTier3_360 :: TxFixture
txTier3_360 = mkTxFixture baseBody {bOutputs = replicate 360 (outputItem False False 0 (bytes 28 0x21))}

-- | 819 canonical ascending spend inputs (3 + 819*40 = 32,763 B Tier-3).
txInputs819 :: TxFixture
txInputs819 = mkTxFixture baseBody {bInputs = [inputItem (bytes 32 0x10) (toInteger i) | i <- [0 .. 818 :: Int]]}

chunkHashesOf :: ByteString -> [ByteString]
chunkHashesOf bs = go 0
  where
    tot = BS.length bs
    c = fromInteger scanChunkBytes
    go off
      | off >= tot = []
      | otherwise = blake256 (BS.take c (BS.drop off bs)) : go (off + c)

initCtrlD :: Data
initCtrlD =
  Constr
    0
    [ I 1, I 0, I 0, I 0, I 0, B "", I 0, I 0, I 0, I 0, I 0
    , B "", B "", B "", I 0, List [], I (-1), I 0, I 0, I (-1), I (-1), I (-1), I 0
    ]

-- | Control state for @out16k1200@ after scanning @k@ assets (@0 < k < 1200@).
-- At @k = 1023@, the MMR frontier holds 10 peaks; stepping to @k = 1024@ executes
-- a 10-peak carry cascade across an 8,190 B 2-chunk window (@chunk1 <> chunk2@).
ctrl16kAtAsset :: Int -> Data
ctrl16kAtAsset k =
  Constr
    0
    [ I 1 -- version
    , I 3 -- stageAsset
    , I (74 + 4 * toInteger k) -- cursor
    , I 3 -- entries
    , I 0 -- opt_count
    , B canonicalAddr -- address
    , I 5_000_000 -- lovelace
    , I (40 + 4 * toInteger k) -- cardano_value_size
    , I 1 -- policies_remaining
    , I (1200 - toInteger k) -- assets_remaining
    , I (toInteger k) -- policy_asset_cursor
    , B "" -- prev_policy
    , B pol0 -- curr_policy
    , B (be 2 (toInteger (k - 1))) -- prev_asset
    , I (toInteger k) -- asset_count
    , List [Constr 0 [I h, B d] | (h, d) <- peaksOf (take k assetLeaves1200)]
    , I (-1), I 0, I 0, I (-1), I (-1), I (-1), I 0
    ]

-- | Envelope-terminal control state for @out16k1200@ entering @step_03_datum@.
ctrl16kDatumReady :: Data
ctrl16kDatumReady =
  Constr
    0
    [ I 1, I 7, I 16_384, I 3, I 1, B canonicalAddr, I 5_000_000, I 4_840
    , I 0, I 0, I 0, B pol0, B "", B "", I 1200
    , List [Constr 0 [I h, B d] | (h, d) <- peaksOf assetLeaves1200]
    , I 4_878, I 11_506, I 0, I (-1), I (-1), I (-1), I 0
    ]

scanStateD :: Data -> Integer -> ByteString -> Data -> Integer -> Data
scanStateD sub idx item ctrlD outcome =
  Constr
    0
    [ sub
    , I idx
    , I (toInteger (BS.length item))
    , B (blake256 item)
    , List (B <$> chunkHashesOf item)
    , ctrlD
    , I outcome
    ]

-- | 5-chunk bounded item proofs & canonical descriptor CBOR for @out16k1200@.
descriptor16k1200 :: Integer -> (ByteString, ByteString, [Data])
descriptor16k1200 outIdx =
  let chunks = go 0
      go off
        | off >= BS.length out16k1200 = []
        | otherwise = BS.take 4095 (BS.drop off out16k1200) : go (off + 4095)
      leaves = zipWith (chunkHash 2 outIdx) [0 ..] chunks
      pks = peaksOf leaves
      pksD = List [Constr 0 [I h, B d] | (h, d) <- pks]
      proofs =
        [ Constr 0 [I 1, I 2, I outIdx, I 16_384, I (toInteger i), B c, pksD, List (B <$> pathOf leaves i)]
        | (i, c) <- zip [0 ..] chunks
        ]
      comm = itemCommitment 2 outIdx out16k1200
      fr = fromJust (frontierCommitment 1200 (peaksOf assetLeaves1200))
      s0 = Summary (bytes 32 0x00) 1 1
      desc =
        Desc
          { dVersion = 1
          , dIndex = outIdx
          , dTotal = 16_384
          , dItem = comm
          , dAddress = canonicalAddr
          , dCoin = 5_000_000
          , dAssetCount = 1200
          , dFrontier = fr
          , dValueSize = 4_840
          , dLanguage = -1
          , dScriptHash = ""
          , dScriptTotal = 0
          , dScriptItem = ""
          , dS1 = s0
          , dS2 = s0
          , dS3 = s0
          }
   in (fromJust (encodeDesc desc), comm, proofs)

-- | 5-chunk bounded item proofs & canonical descriptor CBOR for @out16kMalformed@.
descriptor16kBad :: Integer -> (ByteString, ByteString, [Data])
descriptor16kBad outIdx =
  let chunks = go 0
      go off
        | off >= BS.length out16kMalformed = []
        | otherwise = BS.take 4095 (BS.drop off out16kMalformed) : go (off + 4095)
      leaves = zipWith (chunkHash 2 outIdx) [0 ..] chunks
      pks = peaksOf leaves
      pksD = List [Constr 0 [I h, B d] | (h, d) <- pks]
      proofs =
        [ Constr 0 [I 1, I 2, I outIdx, I 16_384, I (toInteger i), B c, pksD, List (B <$> pathOf leaves i)]
        | (i, c) <- zip [0 ..] chunks
        ]
      comm = itemCommitment 2 outIdx out16kMalformed
      fr = fromJust (frontierCommitment 0 [])
      s0 = Summary (bytes 32 0x00) 1 1
      desc =
        Desc 1 outIdx 16_384 comm canonicalAddr 5_000_000 0 fr 5 (-1) "" 0 "" s0 s0 s0
   in (fromJust (encodeDesc desc), comm, proofs)

-- =============================================================================
-- 1. min_fee
-- =============================================================================

minFeeRows :: [TestTree]
minFeeRows =
  let cat4 = [0, 0, 0, 8 :: Word8]
      fKey = Constr 0 [B (bytes 32 0x75), I 19]
      fKeyBs = serialise fKey
      -- 9 fields x 32,768 B Tier-3 certs simultaneously
      hs = [bytes 32 (0x10 + fromIntegral i) | i <- [0 .. 8 :: Int]]
      bodyCbor =
        "\x8c"
          <> h32 (hs !! 0) <> h32 (hs !! 1) <> h32 (hs !! 2)
          <> "\x1a\x00\x03\x0d\x40\x20\x20"
          <> h32 (hs !! 3) <> h32 (hs !! 4) <> h32 (hs !! 5)
          <> h32 emptySih <> h32 emptySih <> "\x00"
      bodyData =
        Constr 0
          [ B (hs !! 0), B (hs !! 1), B (hs !! 2), I 200_000, I (-1), I (-1)
          , B (hs !! 3), B (hs !! 4), B (hs !! 5), B emptySih, B emptySih, I 0
          ]
      tid = blake256 ("MidgardNativeTxBodyV1\x01" <> bodyCbor)
      wsCbor = "\x83" <> h32 (hs !! 7) <> h32 (hs !! 6) <> h32 (hs !! 8)
      wsData = Constr 0 [B (hs !! 7), B (hs !! 6), B (hs !! 8)]
      wsHash = blake256 wsCbor
      compactNorm = "\x84\x01" <> bodyCbor <> h32 wsHash <> "\x00"
      compactForc = "\x83\x01" <> bodyCbor <> h32 wsHash
      certRefFor i = refAt (0x70 + fromIntegral i) 0
      certIn i =
        TxInInfo (certRefFor i) $
          TxOut
            (scriptAddress fpPolicy)
            (value 2_000_000 [(cs fpPolicy, tn fieldPreimageCertificateAssetName, 1)])
            (inline (Constr 0 [B (bytes 28 0xab), B tid, I (toInteger i), B (hs !! i), I 32_768, List [B (bytes 32 0xaa), B (bytes 32 0xbb), B (bytes 32 0xcc)]]))
            Nothing
      mkStep2Row dirLabel scenLabel sub compactBytes =
        let nm = BS.pack cat4 <> hash28 0x5b
            st = Constr 0 [sub, Constr 0 [bodyData, B wsHash], B tid, I 44, I 155_381]
            tx0 = finalizeBaseTx nm (some st) (certIn <$> [0 .. 8 :: Int])
            cars = [Constr 2 [I (refAtIdx tx0 (certRefFor i)), List []] | i <- [0 .. 8 :: Int]]
            red = Constr 1 [Constr 0 [I (inputAt tx0), I (outputAtAddr roles.proofAddress tx0), I (redeemerAt tx0 (Minting roles.proofPolicy)), B compactBytes, wsData, List cars]]
            txFull = spendTxWith tx0 red
         in runMatrixCase
              "min_fee"
              dirLabel
              scenLabel
              txFull
              [ spendRun "fraud_proofs/min_fee/step_02.main.spend" (step2FinalParams roles) txFull
              , fraudMintRun txFull
              ]
      -- Step 01 AcceptedSource 64-depth Branch MPF + mpf_chunked_verify
      tfBase = mkTxFixture baseBody {bFee = 200_000}
      st1Out = Constr 0 [acceptedSubject tfBase.tfTxId, tfBase.tfForcedCompactData, B tfBase.tfTxId, I 44, I 155_381]
      (txS1, inclS1, _) = accepted64Tx cat4 11 tfBase none st1Out
      txS1Full = spendTxWith txS1 {referenceInputs = txS1.referenceInputs <> [protocolRef 44 155_381]} (Constr 1 [Constr 0 [acceptedSourceArg inclS1]])
   in [ runMatrixCase
          "min_fee"
          "DirA"
          "step_01 64-depth Branch MPF + mpf_chunked_verify"
          txS1Full
          [ spendRun "fraud_proofs/min_fee/step_01.main.spend" (step1Params threadCs <> [B protocolPolicy]) txS1Full
          , chunkVerifyRun txS1Full
          ]
      , mkStep2Row "DirA" "step_02 9x32KB Tier-3 O(1) + fraud_proof.mint" (acceptedSubject tid) compactNorm
      , mkStep2Row "DirB" "step_02 compound fault (Phase 12) 9x32KB Tier-3 + fraud_proof.mint" (forcedSubject tid fKeyBs (Just (Constr 46 []))) compactForc
      ]

-- =============================================================================
-- 2. network_id
-- =============================================================================

networkIdRows :: [TestTree]
networkIdRows =
  let cat4 = [0, 0, 0, 9 :: Word8]
      fKeyBs = serialise (Constr 0 [B (bytes 32 0x77), I 0])
      -- Dir A step_02: OutputNetwork(0) on 16,384 B / 1,200-asset foreign output in 32,768 B Tier-3 field 2 + grammar cert
      f2For = txTier3OutForeign.tfFields !! 2
      (cRefA, chRefsA, t3RefsA) = tier3FieldRefs 0x60 txTier3OutForeign.tfTxId 2 f2For
      gRefA = refAt 0x62 0
      gInA = TxInInfo gRefA (grammarCertOut txTier3OutForeign.tfTxId 2 [out16k1200Net1, out16kPad])
      st2A = Constr 0 [B txTier3OutForeign.tfTxId, I 0, Constr 1 [I 0], none]
      nmA = BS.pack cat4 <> hash28 0x51
      txA0 = finalizeBaseTx nmA (some st2A) (gInA : t3RefsA)
      openA = bodyOpening txTier3OutForeign.tfCompactNormal (tier3Carriage txA0 cRefA chRefsA)
      redA = Constr 1 [Constr 0 [I (inputAt txA0), I (outputAtAddr roles.proofAddress txA0), I (redeemerAt txA0 (Minting roles.proofPolicy)), some openA, some (I (refAtIdx txA0 gRefA))]]
      txAFull = spendTxWith txA0 redA
      step02Params = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes roles.threadPolicy), B fpPolicy, B grammarPolicy]
      -- Dir B forced_scan helper
      scanParams = [B nextHash, B (symbolBytes threadCs), B fpPolicy]
      boundD tf = Constr 0 [B tf.tfTxId, I tf.tfSpec.bNetworkId, B fKeyBs]
      scanningD tf cpHash = Constr 2 [boundD tf, B cpHash]
      done2D tf = Constr 0 [B tf.tfTxId, I tf.tfSpec.bNetworkId, Constr 2 [], some (B fKeyBs)]
      -- Dir B1: forced_scan Advance(2) over 32,768 B Tier-3 field 2 containing 16,384 B / 1,200-asset output + 16,377 B output -> exits to step_02
      f2B1 = txTier3Out32k.tfFields !! 2
      (cRefB1, chRefsB1, t3RefsB1) = tier3FieldRefs 0x60 txTier3Out32k.tfTxId 2 f2B1
      wcB1 = walkCheckpoint txTier3Out32k.tfTxId 2 32_768 2 0 1
      nmB1 = BS.pack cat4 <> hash28 0x52
      txB10 =
        emptyTx
          { inputs = [threadIn nmB1 (stepDatum (some (scanningD txTier3Out32k (walkDigest wcB1))))]
          , referenceInputs = t3RefsB1
          , outputs = [nextOut nextHash nmB1 (stepDatum (some (done2D txTier3Out32k)))]
          , signatories = [prover]
          }
      openB1 = bodyOpening txTier3Out32k.tfCompactForced (tier3Carriage txB10 cRefB1 chRefsB1)
      txB1Full = spendTxWith txB10 (Constr 1 [Constr 4 [I (inputAt txB10), I 0, openB1, B wcB1, I 2]])
      -- Dir B2: forced_scan Advance(64) max-batch on 360-output Tier-3 field 2
      f2B2 = txTier3_360.tfFields !! 2
      totB2 = toInteger (BS.length f2B2)
      (cRefB2, chRefsB2, t3RefsB2) = tier3FieldRefs 0x60 txTier3_360.tfTxId 2 f2B2
      hdrLenB2 = toInteger (BS.length (arrayHeader 360))
      itemWB2 = toInteger (BS.length (encItem (outputItem False False 0 (bytes 28 0x21))))
      wcStartB2 = walkCheckpoint txTier3_360.tfTxId 2 totB2 360 0 hdrLenB2
      wcAfter64 = walkCheckpoint txTier3_360.tfTxId 2 totB2 360 64 (hdrLenB2 + 64 * itemWB2)
      nmB2 = BS.pack cat4 <> hash28 0x53
      txB20 =
        emptyTx
          { inputs = [threadIn nmB2 (stepDatum (some (scanningD txTier3_360 (walkDigest wcStartB2))))]
          , referenceInputs = t3RefsB2
          , outputs = [nextOut ownScript nmB2 (stepDatum (some (scanningD txTier3_360 (walkDigest wcAfter64))))]
          , signatories = [prover]
          }
      openB2 = bodyOpening txTier3_360.tfCompactForced (tier3Carriage txB20 cRefB2 chRefsB2)
      txB2Full = spendTxWith txB20 (Constr 1 [Constr 4 [I (inputAt txB20), I 0, openB2, B wcStartB2, I 64]])
      -- Dir B3: forced_scan Advance(2) non-canonical exit on 16,384 B / 1,200-asset + 0xff non-canonical output -> exits to step_02
      f2B3 = txTier3OutNonCanon.tfFields !! 2
      (cRefB3, chRefsB3, t3RefsB3) = tier3FieldRefs 0x60 txTier3OutNonCanon.tfTxId 2 f2B3
      wcB3 = walkCheckpoint txTier3OutNonCanon.tfTxId 2 32_768 2 0 1
      nmB3 = BS.pack cat4 <> hash28 0x54
      txB30 =
        emptyTx
          { inputs = [threadIn nmB3 (stepDatum (some (scanningD txTier3OutNonCanon (walkDigest wcB3))))]
          , referenceInputs = t3RefsB3
          , outputs = [nextOut nextHash nmB3 (stepDatum (some (done2D txTier3OutNonCanon)))]
          , signatories = [prover]
          }
      openB3 = bodyOpening txTier3OutNonCanon.tfCompactForced (tier3Carriage txB30 cRefB3 chRefsB3)
      txB3Full = spendTxWith txB30 (Constr 1 [Constr 4 [I (inputAt txB30), I 0, openB3, B wcB3, I 2]])
      -- Dir B4: forced_step compound fault (body network mismatch vs ValueNotPreserved) with 64-depth inline MPF
      txNet1 = mkTxFixture baseBody {bNetworkId = 1}
      (fRootNet, fMemNet) = forced64Membership 22 (Constr 0 [B (bytes 32 0x77), I 0]) (forcedLeaf txNet1 (Just (Constr 46 [])))
      hdrNet = headerDataFor emptyRoot 0 fRootNet 1
      nmNet = threadNameFor cat4 hdrNet
      txB40 =
        emptyTx
          { inputs = [threadIn nmNet (stepDatum (some (Constr 0 [])))]
          , outputs = [nextOut nextHash nmNet (stepDatum (some (Constr 0 [B txNet1.tfTxId, I 1, Constr 0 [], some (B fKeyBs)])))]
          , signatories = [prover]
          }
      txB4Full = spendTxWith txB40 (Constr 1 [Constr 0 [I (inputAt txB40), I 0, hdrNet, fMemNet]])
   in [ runMatrixCase
          "network_id"
          "DirA"
          "step_02 16KB/1200-asset foreign output (Tier-3 + grammar cert) + fraud_proof.mint"
          txAFull
          [ spendRun "fraud_proofs/network_id/step_02.main.spend" step02Params txAFull
          , fraudMintRun txAFull
          ]
      , runMatrixCase
          "network_id"
          "DirB"
          "forced_scan Advance(2) on 32KB Tier-3 w/ 16KB/1200-asset output -> step_02"
          txB1Full
          [spendRun "fraud_proofs/network_id/forced_scan.main.spend" scanParams txB1Full]
      , runMatrixCase
          "network_id"
          "DirB"
          "forced_scan Advance(64) max batch on 360-output Tier-3"
          txB2Full
          [spendRun "fraud_proofs/network_id/forced_scan.main.spend" scanParams txB2Full]
      , runMatrixCase
          "network_id"
          "DirB"
          "forced_scan non-canonical output clean exit -> step_02"
          txB3Full
          [spendRun "fraud_proofs/network_id/forced_scan.main.spend" scanParams txB3Full]
      , runMatrixCase
          "network_id"
          "DirB"
          "forced_step compound fault (body vs Phase 12) 64-depth inline MPF"
          txB4Full
          [spendRun "fraud_proofs/network_id/forced_step.main.spend" [B terminalHash, B nextHash, B (symbolBytes threadCs)] txB4Full]
      ]

-- =============================================================================
-- 3. min_ada
-- =============================================================================

minAdaRows :: [TestTree]
minAdaRows =
  let cat4 = [0, 0, 0, 0x1f :: Word8]
      yieldRefIn =
        TxInInfo
          yieldRef
          ( TxOut
              (scriptAddress yieldScriptHash)
              (value 2_000_000 [(cs authPolicy, tn minAdaTxYieldRole, 1)])
              NoOutputDatum
              (Just (ScriptHash (toBuiltin yieldScriptHash)))
          )
      step2Params = [B step03Hash, B (symbolBytes threadCs), B authPolicy]
      yieldParams = [B ownScript, B fpPolicy]
      step3Params = [B step04Hash, B (symbolBytes threadCs)]
      neutralSub tid = Constr 0 [I 1, I 0, I 0, B tid, B "", none]
      -- Step 01 Dir A (64-depth Branch MPF + mpf_chunked_verify) & Dir B compound fault (64-depth inline MPF)
      mkStep1Out dirVal srcKindVal =
        Constr 0 [B "", boolD False, B "", I dirVal, I srcKindVal, B txTier3Out32k.tfTxId, Constr 0 [I 0]]
      (txS1A, inclS1A, _) = accepted64Tx cat4 31 txTier3Out32k none (mkStep1Out 0 0)
      txS1AFull = spendTxWith txS1A (Constr 1 [Constr 0 [none, some inclS1A, Constr 0 [I 0]]])
      fKeyMa = Constr 0 [B (bytes 32 0x74), I 17]
      (fRootMa, fMemMa) = forced64Membership 32 fKeyMa (forcedLeaf txTier3Out32k (Just (Constr 46 [])))
      hdrMa = headerDataFor emptyRoot 0 fRootMa 1
      (txS1B, _) = forcedContinueTx cat4 hdrMa fMemMa none (mkStep1Out 0 1)
      fSrcMa = Constr 0 [I (inputAt txS1B), I (outputAtAddr (scriptAddress nextHash) txS1B), hdrMa, fMemMa]
      txS1BFull = spendTxWith txS1B (Constr 1 [Constr 0 [some fSrcMa, none, Constr 0 [I 0]]])
      -- Co-executing step_02 + step_02_yields.tx on 32,768 B Tier-3 field 2 -> opens 16,384 B / 1,200-asset output
      f2 = txTier3Out32k.tfFields !! 2
      (cRef, chRefs, t3Refs) = tier3FieldRefs 0x60 txTier3Out32k.tfTxId 2 f2
      gcDone = grammarCheckpoint txTier3Out32k.tfTxId 2 (blake256 f2) 32_768 2 2 32_768
      mkStep2YieldRow dirLabel dirVal srcKindVal compactBytes =
        let nm = BS.pack cat4 <> hash28 (0x50 + fromInteger dirVal)
            inSt = Constr 0 [B (grammarDigest gcDone), boolD True, B "", I dirVal, I srcKindVal, B txTier3Out32k.tfTxId, Constr 0 [I 0]]
            outScan = Constr 0 [I dirVal, scanStateD (neutralSub txTier3Out32k.tfTxId) 0 out16k1200 initCtrlD outcomeScanning]
            tx0 =
              emptyTx
                { inputs = [threadIn nm (stepDatum (some inSt))]
                , referenceInputs = yieldRefIn : t3Refs
                , outputs = [nextOut step03Hash nm (stepDatum (some outScan))]
                , signatories = [prover]
                , withdrawals = [(yieldCred, 0)]
                , redeemers = [(Rewarding yieldCred, Constr 0 [])]
                }
            op = bodyOpening compactBytes (tier3Carriage tx0 cRef chRefs)
            red = Constr 1 [Constr 0 [B gcDone, B "", I (inputAt tx0), I 0, I (refAtIdx tx0 yieldRef), op]]
            txFull = spendTxWith tx0 red
         in runMatrixCase
              "min_ada"
              dirLabel
              "step_02 + step_02_yields.tx on 32KB Tier-3 -> 16KB/1200-asset MinAdaTxScan"
              txFull
              [ spendRun "fraud_proofs/min_ada/step_02.main.spend" step2Params txFull
              , ScriptRun "fraud_proofs/min_ada/step_02_yields.tx.withdraw" yieldParams (rewardingContext txFull yieldCred)
              ]
      -- Step 03 4-step batch across 10-peak MMR carry cascade (k = 1023 -> 1027) on 8,190 B 2-chunk window
      win12 = BS.take 8190 (BS.drop 4095 out16k1200)
      mkStep3BatchRow dirLabel dirVal =
        let nm = BS.pack cat4 <> hash28 (0x60 + fromInteger dirVal)
            inSt = Constr 0 [I dirVal, scanStateD (neutralSub txTier3Out32k.tfTxId) 0 out16k1200 (ctrl16kAtAsset 1023) outcomeScanning]
            outSt = Constr 0 [I dirVal, scanStateD (neutralSub txTier3Out32k.tfTxId) 0 out16k1200 (ctrl16kAtAsset 1027) outcomeScanning]
            tx0 =
              emptyTx
                { inputs = [threadIn nm (stepDatum (some inSt))]
                , outputs = [nextOut ownScript nm (stepDatum (some outSt))]
                , signatories = [prover]
                }
            txFull = spendTxWith tx0 (Constr 1 [Constr 0 [B win12, I (inputAt tx0), I 0]])
         in runMatrixCase
              "min_ada"
              dirLabel
              "step_03 4-step batch (10-peak MMR cascade k=1023..1027, 8190B window)"
              txFull
              [spendRun "fraud_proofs/min_ada/step_03.main.spend" step3Params txFull]
      -- Dir B step_03 non-canonical clean exit -> step_04 on 16,384 B malformed output
      winBad = BS.take 8190 out16kMalformed
      nmBad = BS.pack cat4 <> hash28 0x69
      txBad0 =
        emptyTx
          { inputs = [threadIn nmBad (stepDatum (some (Constr 0 [I 1, scanStateD (neutralSub txTier3Out32k.tfTxId) 0 out16kMalformed initCtrlD outcomeScanning])))]
          , outputs = [nextOut step04Hash nmBad (stepDatum (some (Constr 0 [])))]
          , signatories = [prover]
          }
      txBadFull = spendTxWith txBad0 (Constr 1 [Constr 0 [B winBad, I (inputAt txBad0), I 0]])
   in [ runMatrixCase
          "min_ada"
          "DirA"
          "step_01 64-depth Branch MPF + mpf_chunked_verify"
          txS1AFull
          [ spendRun "fraud_proofs/min_ada/step_01.main.spend" (step1Params threadCs) txS1AFull
          , chunkVerifyRun txS1AFull
          ]
      , runMatrixCase
          "min_ada"
          "DirB"
          "step_01 compound fault (Phase 12 ValueNotPreserved) 64-depth inline MPF"
          txS1BFull
          [spendRun "fraud_proofs/min_ada/step_01.main.spend" (step1Params threadCs) txS1BFull]
      , mkStep2YieldRow "DirA" 0 0 txTier3Out32k.tfCompactNormal
      , mkStep3BatchRow "DirA" 0
      , mkStep2YieldRow "DirB" 1 1 txTier3Out32k.tfCompactForced
      , mkStep3BatchRow "DirB" 1
      , runMatrixCase
          "min_ada"
          "DirB"
          "step_03 non-canonical 16KB output clean exit -> step_04"
          txBadFull
          [spendRun "fraud_proofs/min_ada/step_03.main.spend" step3Params txBadFull]
      ]

-- =============================================================================
-- 4. invalid_range
-- =============================================================================

invalidRangeRows :: [TestTree]
invalidRangeRows =
  let cat4 = [0, 0, 0, 6 :: Word8]
      paramsRef = protocolRefWithSlots 1 2 (Constr 0 [I 1_699_999_999_001, I 42, I 1_000])
      txClosed = mkTxFixture baseBody {bStart = 10, bEnd = 11}
      -- Dir A step_01: 64-depth all-Branch MPF + mpf_chunked_verify
      stA = Constr 0 [acceptedSubject txClosed.tfTxId, I 42, Constr 0 [I 10, I 10]]
      (txA0, inclA, _) = accepted64Tx cat4 41 txClosed none stA
      txAFull = spendTxWith txA0 {referenceInputs = txA0.referenceInputs <> [paramsRef]} (Constr 1 [Constr 0 [acceptedSourceArg inclA]])
      -- Dir B step_01: compound fault (Phase 12 ValueNotPreserved) with 64-depth inline MPF
      fKey = Constr 0 [B (bytes 32 0x71), I 4]
      fKeyBs = serialise fKey
      (fRootB, fMemB) = forced64Membership 42 fKey (forcedLeaf txClosed (Just (Constr 46 [])))
      hdrB = headerDataFor emptyRoot 0 fRootB 1
      stB = Constr 0 [forcedSubject txClosed.tfTxId fKeyBs (Just (Constr 46 [])), I 42, Constr 0 [I 10, I 10]]
      (txB0, srcB) = timedForcedContinueTx cat4 hdrB fMemB none stB
      txBFull = spendTxWith txB0 {referenceInputs = txB0.referenceInputs <> [paramsRef]} (Constr 1 [Constr 0 [srcB]])
      -- Dir B step_02 + fraud_proof.mint: compound fault (ExcludesSlot vs Phase 12)
      nm2 = BS.pack cat4 <> hash28 0x44
      tx20 = finalizeBaseTx nm2 (some stB) []
      red2 = Constr 1 [Constr 0 [I (inputAt tx20), I (outputAtAddr roles.proofAddress tx20), I (redeemerAt tx20 (Minting roles.proofPolicy))]]
      tx2Full = spendTxWith tx20 red2
      step2Params = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes roles.threadPolicy)]
   in [ runMatrixCase
          "invalid_range"
          "DirA"
          "step_01 64-depth Branch MPF + mpf_chunked_verify"
          txAFull
          [ spendRun "fraud_proofs/invalid_range/step_01.main.spend" (step1Params threadCs <> [B protocolPolicy]) txAFull
          , chunkVerifyRun txAFull
          ]
      , runMatrixCase
          "invalid_range"
          "DirB"
          "step_01 compound fault (Phase 12) 64-depth inline MPF"
          txBFull
          [spendRun "fraud_proofs/invalid_range/step_01.main.spend" (step1Params threadCs <> [B protocolPolicy]) txBFull]
      , runMatrixCase
          "invalid_range"
          "DirB"
          "step_02 compound fault (ExcludesSlot vs Phase 12) + fraud_proof.mint"
          tx2Full
          [ spendRun "fraud_proofs/invalid_range/step_02.main.spend" step2Params tx2Full
          , fraudMintRun tx2Full
          ]
      ]

-- =============================================================================
-- 5. transaction_output_non_canonical
-- =============================================================================

toncRows :: [TestTree]
toncRows =
  let cat4 = [0, 0, 0, 0x29 :: Word8]
      fKeyBs = serialise (Constr 0 [B (bytes 32 0x72), I 5])
      accSub = acceptedSubject txTier3Out32k.tfTxId
      forCompSub = forcedSubject txTier3Out32k.tfTxId fKeyBs (Just (Constr 46 []))
      step2Params = [B scanHash, B terminalHash, B (symbolBytes threadCs), B fpPolicy, B grammarPolicy]
      step3Params = [B step03DatumHash, B terminalHash, B (symbolBytes threadCs)]
      step3DatumParams = [B terminalHash, B (symbolBytes threadCs)]
      step4Params = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes roles.threadPolicy)]
      -- Step 02: open 16,384 B / 1,200-asset output from 32,768 B Tier-3 field 2 + grammar cert
      f2 = txTier3Out32k.tfFields !! 2
      (cRef, chRefs, t3Refs) = tier3FieldRefs 0x60 txTier3Out32k.tfTxId 2 f2
      gRef = refAt 0x62 0
      gIn = TxInInfo gRef (grammarCertOut txTier3Out32k.tfTxId 2 [out16k1200, out16kPad])
      nm2 = BS.pack cat4 <> hash28 0x51
      tx20 =
        emptyTx
          { inputs = [threadIn nm2 (stepDatum (some (Constr 0 [accSub, I 0])))]
          , referenceInputs = gIn : t3Refs
          , outputs = [nextOut scanHash nm2 (stepDatum (some (scanStateD accSub 0 out16k1200 initCtrlD outcomeScanning)))]
          , signatories = [prover]
          }
      open2 = bodyOpening txTier3Out32k.tfCompactNormal (tier3Carriage tx20 cRef chRefs)
      tx2Full = spendTxWith tx20 (Constr 1 [Constr 0 [I (inputAt tx20), I 0, open2, some (I (refAtIdx tx20 gRef)), boolD False]])
      -- Step 03: 10-peak MMR carry cascade (k = 1023 -> 1024) on 8,190 B 2-chunk window
      win12 = BS.take 8190 (BS.drop 4095 out16k1200)
      nm3 = BS.pack cat4 <> hash28 0x52
      tx30 =
        emptyTx
          { inputs = [threadIn nm3 (stepDatum (some (scanStateD accSub 0 out16k1200 (ctrl16kAtAsset 1023) outcomeScanning)))]
          , outputs = [nextOut ownScript nm3 (stepDatum (some (scanStateD accSub 0 out16k1200 (ctrl16kAtAsset 1024) outcomeScanning)))]
          , signatories = [prover]
          }
      tx3Full = spendTxWith tx30 (Constr 1 [Constr 0 [I (inputAt tx30), I 0, B win12]])
      -- Step 03_datum: 64-node batch on 11,506 B multi-chunk datum of out16k1200 (8,190 B window)
      nm3d = BS.pack cat4 <> hash28 0x53
      scanDone = scanStateD forCompSub 0 out16k1200 ctrl16kDatumReady outcomeCanonical
      listStartedRoot = blake256 (serialise (Constr 0 [boolD True]))
      tx3d0 =
        emptyTx
          { inputs = [threadIn nm3d (stepDatum (some (Constr 0 [scanDone, I 4_878, B emptyStackRoot])))]
          , outputs = [nextOut ownScript nm3d (stepDatum (some (Constr 0 [scanDone, I 4_942, B listStartedRoot])))]
          , signatories = [prover]
          }
      tx3dFull = spendTxWith tx3d0 (Constr 1 [Constr 0 [I (inputAt tx3d0), I 0, B win12, List [], B emptyStackRoot, I 64]])
      -- Step 04 Dir B compound fault (OutputNonCanonical 0 vs Phase 12) + fraud_proof.mint
      nm4 = BS.pack cat4 <> hash28 0x54
      tx40 = finalizeBaseTx nm4 (some (scanStateD forCompSub 0 out16kMalformed initCtrlD outcomeNonCanonical)) []
      red4 = Constr 1 [Constr 0 [I (inputAt tx40), I (outputAtAddr roles.proofAddress tx40), I (redeemerAt tx40 (Minting roles.proofPolicy))]]
      tx4Full = spendTxWith tx40 red4
   in [ runMatrixCase
          "transaction_output_non_canonical"
          "DirA"
          "step_02 open 16KB/1200-asset output from 32KB Tier-3 + grammar cert"
          tx2Full
          [spendRun "fraud_proofs/transaction_output_non_canonical/step_02.main.spend" step2Params tx2Full]
      , runMatrixCase
          "transaction_output_non_canonical"
          "DirA"
          "step_03 10-peak MMR cascade (k=1023->1024, 8190B 2-chunk window)"
          tx3Full
          [spendRun "fraud_proofs/transaction_output_non_canonical/step_03.main.spend" step3Params tx3Full]
      , runMatrixCase
          "transaction_output_non_canonical"
          "DirB"
          "step_03_datum 64-node batch on 11.5KB multi-chunk datum (8190B window)"
          tx3dFull
          [spendRun "fraud_proofs/transaction_output_non_canonical/step_03_datum.main.spend" step3DatumParams tx3dFull]
      , runMatrixCase
          "transaction_output_non_canonical"
          "DirB"
          "step_04 compound fault (Phase 12) + fraud_proof.mint"
          tx4Full
          [ spendRun "fraud_proofs/transaction_output_non_canonical/step_04.main.spend" step4Params tx4Full
          , fraudMintRun tx4Full
          ]
      ]

-- =============================================================================
-- 6. resolved_output_non_canonical
-- =============================================================================

roncRows :: [TestTree]
roncRows =
  let cat4 = [0, 0, 0, 0x2b :: Word8]
      tf = mkTxFixture baseBody
      accSub = acceptedSubject tf.tfTxId
      fKeyBs = serialise (Constr 0 [B (bytes 32 0x73), I 6])
      forCompSub = forcedSubject tf.tfTxId fKeyBs (Just (Constr 46 []))
      -- Step 01_pre_state Arms 1 & 2 with real 64-depth all-Branch MPF + mpf_chunked_verify
      priorRoot = bytes 32 0xaa
      postRoot = bytes 32 0xbb
      evKey = Constr 2 [B tf.tfTxId]
      evVal = Constr 0 [I 0, Constr 2 []]
      stepVal = Constr 0 [I 1, I 0, evKey, Constr 2 [], B priorRoot, B postRoot, I 0, I 0]
      (evNeighs, evRefs, evIns) = mpfChunkRefs 61
      (stNeighs, stRefs, stIns) = mpfChunkRefs 62
      evPhas = mkBranch64Root (serialise evKey) (serialise evVal) evNeighs
      stPhas = mkBranch64Root (serialise (I 0)) (serialise stepVal) stNeighs
      hdr =
        Constr
          0
          [ B emptyRoot, B emptyRoot, B emptyRoot, B emptyRoot, B emptyRoot, B emptyRoot
          , B (countedRoot 4 stPhas 1), B (countedRoot 5 evPhas 1), I 0, I 0, I 1, I 0, I 1_000, I 2_000, I 0
          , B (hash28 0x00), B (hash28 0x01)
          ]
      nmPre = threadNameFor cat4 hdr
      preParams = [B nextHash, B (symbolBytes threadCs)]
      inPend = Constr 0 [accSub, I 0, I 0]
      stagedSt = Constr 1 [accSub, I 0, I 0, I 0]
      boundSt = Constr 0 [accSub, I 0, I 0, B priorRoot]
      -- Arm 1: StageEvent
      txStg0 =
        emptyTx
          { inputs = [threadIn nmPre (stepDatum (some inPend))]
          , referenceInputs = evIns
          , outputs = [nextOut ownScript nmPre (stepDatum (some stagedSt))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          }
      evIdxs = List [I (refAtIdx txStg0 r) | r <- evRefs]
      evClaim = Constr 0 [Constr 0 [], B evPhas, B (serialise evKey), B (blake256 (serialise evVal)), evIdxs]
      evCarried = Constr 0 [B evPhas, evKey, evVal, Constr 1 [Constr 0 [evIdxs]]]
      txStgFull = spendTxWith (txStg0 {redeemers = [(chunkPurpose, evClaim)]}) (Constr 1 [Constr 1 [I (inputAt txStg0), I 0, hdr, evCarried]])
      -- Arm 2: FinishStep
      txFin0 =
        emptyTx
          { inputs = [threadIn nmPre (stepDatum (some stagedSt))]
          , referenceInputs = stIns
          , outputs = [nextOut nextHash nmPre (stepDatum (some boundSt))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          }
      stIdxs = List [I (refAtIdx txFin0 r) | r <- stRefs]
      stClaim = Constr 0 [Constr 0 [], B stPhas, B (serialise (I 0)), B (blake256 (serialise stepVal)), stIdxs]
      stCarried = Constr 0 [B stPhas, I 0, stepVal, Constr 1 [Constr 0 [stIdxs]]]
      txFinFull = spendTxWith (txFin0 {redeemers = [(chunkPurpose, stClaim)]}) (Constr 1 [Constr 2 [I (inputAt txFin0), I 0, hdr, stCarried]])
      -- Step 03: authenticate 16,384 B / 1,200-asset descriptor under 64-depth prior_root MPF + mpf_chunked_verify
      (desc16k, _, proofs16k) = descriptor16k1200 0
      inpTx = bytes 32 0x11
      inKey = inputItem inpTx 0
      (uNeighs, uRefs, uIns) = mpfChunkRefs 63
      uRoot = mkBranch64Root inKey desc16k uNeighs
      nm3 = BS.pack cat4 <> hash28 0x53
      tx30 =
        emptyTx
          { inputs = [threadIn nm3 (stepDatum (some (Constr 0 [accSub, B uRoot, Constr 0 [B inpTx, I 0]])))]
          , referenceInputs = uIns
          , outputs = [nextOut scanHash nm3 (stepDatum (some (Constr 0 [accSub, B desc16k, initCtrlD])))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          }
      uIdxs = List [I (refAtIdx tx30 r) | r <- uRefs]
      uClaim = Constr 0 [Constr 0 [], B uRoot, B inKey, B (blake256 desc16k), uIdxs]
      tx3Full = spendTxWith (tx30 {redeemers = [(chunkPurpose, uClaim)]}) (Constr 1 [Constr 0 [I (inputAt tx30), I 0, B desc16k, Constr 1 [Constr 0 [uIdxs]]]])
      -- Step 04: Advance across 10-peak MMR carry cascade (k = 1023 -> 1024) with TWO 4,095 B ChunkProofV1s (5-chunk MMR)
      nm4 = BS.pack cat4 <> hash28 0x54
      tx40 =
        emptyTx
          { inputs = [threadIn nm4 (stepDatum (some (Constr 0 [accSub, B desc16k, ctrl16kAtAsset 1023])))]
          , outputs = [nextOut ownScript nm4 (stepDatum (some (Constr 0 [accSub, B desc16k, ctrl16kAtAsset 1024])))]
          , signatories = [prover]
          }
      tx4Full = spendTxWith tx40 (Constr 1 [Constr 0 [I (inputAt tx40), I 0, Constr 0 [proofs16k !! 1, some (proofs16k !! 2)]]])
      -- Step 04 Dir B compound fault: non-canonical 16,384 B resolved output exits to step_05 True
      (descBad, _, proofsBad) = descriptor16kBad 0
      nm4b = BS.pack cat4 <> hash28 0x55
      tx4b0 =
        emptyTx
          { inputs = [threadIn nm4b (stepDatum (some (Constr 0 [forCompSub, B descBad, initCtrlD])))]
          , outputs = [nextOut terminalHash nm4b (stepDatum (some (Constr 0 [forCompSub, boolD True])))]
          , signatories = [prover]
          }
      tx4bFull = spendTxWith tx4b0 (Constr 1 [Constr 0 [I (inputAt tx4b0), I 0, Constr 0 [proofsBad !! 0, some (proofsBad !! 1)]]])
      -- Step 05 Dir B compound fault + fraud_proof.mint
      nm5 = BS.pack cat4 <> hash28 0x56
      tx50 = finalizeBaseTx nm5 (some (Constr 0 [forCompSub, boolD True])) []
      tx5Full = spendTxWith tx50 (Constr 1 [Constr 0 [I (inputAt tx50), I (outputAtAddr roles.proofAddress tx50), I (redeemerAt tx50 (Minting roles.proofPolicy))]])
      step5Params = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes roles.threadPolicy)]
   in [ runMatrixCase
          "resolved_output_non_canonical"
          "DirA"
          "step_01_pre_state Arm 1 StageEvent 64-depth Branch MPF + mpf_chunked_verify"
          txStgFull
          [ spendRun "fraud_proofs/resolved_output_non_canonical/step_01_pre_state.main.spend" preParams txStgFull
          , chunkVerifyRun txStgFull
          ]
      , runMatrixCase
          "resolved_output_non_canonical"
          "DirA"
          "step_01_pre_state Arm 2 FinishStep 64-depth Branch MPF + mpf_chunked_verify"
          txFinFull
          [ spendRun "fraud_proofs/resolved_output_non_canonical/step_01_pre_state.main.spend" preParams txFinFull
          , chunkVerifyRun txFinFull
          ]
      , runMatrixCase
          "resolved_output_non_canonical"
          "DirA"
          "step_03 16KB/1200-asset descriptor 64-depth Branch MPF + mpf_chunked_verify"
          tx3Full
          [ spendRun "fraud_proofs/resolved_output_non_canonical/step_03.main.spend" [B scanHash, B (symbolBytes threadCs)] tx3Full
          , chunkVerifyRun tx3Full
          ]
      , runMatrixCase
          "resolved_output_non_canonical"
          "DirA"
          "step_04 Advance 10-peak MMR cascade on 16KB/1200-asset (2x4095B ChunkProofs)"
          tx4Full
          [spendRun "fraud_proofs/resolved_output_non_canonical/step_04.main.spend" [B step04DatumHash, B terminalHash, B (symbolBytes threadCs)] tx4Full]
      , runMatrixCase
          "resolved_output_non_canonical"
          "DirB"
          "step_04 non-canonical 16KB resolved output (2x4095B ChunkProofs) -> step_05"
          tx4bFull
          [spendRun "fraud_proofs/resolved_output_non_canonical/step_04.main.spend" [B step04DatumHash, B terminalHash, B (symbolBytes threadCs)] tx4bFull]
      , runMatrixCase
          "resolved_output_non_canonical"
          "DirB"
          "step_05 compound fault (Phase 12) + fraud_proof.mint"
          tx5Full
          [ spendRun "fraud_proofs/resolved_output_non_canonical/step_05.main.spend" step5Params tx5Full
          , fraudMintRun tx5Full
          ]
      ]

-- =============================================================================
-- 7. da_hash_preimage
-- =============================================================================

daHashPreimageRows :: [TestTree]
daHashPreimageRows =
  let cat4 = [0, 0, 0, 3 :: Word8]
      params = step1Params threadCs
      mkHeaderFor dom r =
        let r31 = B (bytes 32 0x31)
            t0 = 1_700_000_000_000 :: Integer
            rf d = if d == dom then B (countedRoot dom r 1) else r31
            cf d = if d == dom || (dom >= 4 && d == 0) then 1 else 0
         in Constr
              0
              [ r31, r31, rf 0, rf 1, rf 2, rf 3, rf 4, rf 5, I (cf 0), I (cf 1), I (cf 2), I (cf 3), I (t0 - 1000), I t0, I 0
              , B (hash28 0x0a), B (hash28 0x0c)
              ]
      key32 = bytes 32 0x99
      -- 7a: Arm 2 streaming Blake2b-256 Start on 32,769 B transactions_root leaf + 64-depth Branch MPF
      leaf32k = BS.pack (take 32_769 (cycle [0x31, 0x41, 0x59, 0x26, 0x53]))
      vh32k = blake256 leaf32k
      (n7a, r7a, ins7a) = mpfChunkRefs 71
      root7a = mkBranch64Root key32 leaf32k n7a
      hdr7a = mkHeaderFor 2 root7a
      nm7a = threadNameFor cat4 hdr7a
      (cv1, cur1) = advanceBlake2b256 initialChaining256 0 32_769 (BS.take 128 leaf32k)
      st7a1 = Constr 1 [B vh32k, B cv1, I cur1, I 32_769]
      tx7a0 =
        emptyTx
          { inputs = [threadIn nm7a (stepDatum none)]
          , referenceInputs = [hubRefIn, blockRefIn hdr7a] <> ins7a
          , outputs = [nextOut ownScript nm7a (stepDatum (some st7a1))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          }
      idxs7a = List [I (refAtIdx tx7a0 r) | r <- r7a]
      claim7a = Constr 0 [Constr 0 [], B root7a, B key32, B vh32k, idxs7a]
      red7a =
        Constr
          1
          [ Constr
              2
              [ I (inputAt tx7a0), I 0, I (refAtIdx tx7a0 hubRef), I (refAtIdx tx7a0 blockRef)
              , B key32, B vh32k, B root7a, Constr 1 [Constr 0 [idxs7a]], I 32_769, B (BS.take 128 leaf32k)
              ]
          ]
      tx7aFull = spendTxWith (tx7a0 {redeemers = [(chunkPurpose, claim7a)]}) red7a
      -- 7b: Arm 2 Step (256 B = 2 blocks) on 32,769 B leaf
      (cv2, cur2) = advanceBlake2b256 cv1 cur1 32_769 (BS.take 256 (BS.drop 128 leaf32k))
      st7a2 = Constr 1 [B vh32k, B cv2, I cur2, I 32_769]
      tx7b0 =
        emptyTx
          { inputs = [threadIn nm7a (stepDatum (some st7a1))]
          , outputs = [nextOut ownScript nm7a (stepDatum (some st7a2))]
          , signatories = [prover]
          }
      tx7bFull = spendTxWith tx7b0 (Constr 1 [Constr 2 [I (inputAt tx7b0), I 0, B (BS.take 256 (BS.drop 128 leaf32k))]])
      -- 7c: Arm 3 subArm 0 (chunked raw bytes) on 16,385 B oversized deposits_root leaf + 64-depth Branch MPF
      leaf16k = BS.pack (take 16_385 (cycle [0xab, 0xcd, 0xef, 0x01, 0x23]))
      vh16k = blake256 leaf16k
      rawChunks16k = split leaf16k
      rawChunkRefs16k = [refAt 0x67 n | (n, _) <- zip [0 ..] rawChunks16k]
      rawChunkIns16k = zipWith (\r c -> TxInInfo r (TxOut wallet (adaValue 2_000_000) (inline (B c)) Nothing)) rawChunkRefs16k rawChunks16k
      (n7c, r7c, ins7c) = mpfChunkRefs 72
      root7c = mkBranch64Root key32 leaf16k n7c
      hdr7c = mkHeaderFor 3 root7c
      nm7c = threadNameFor cat4 hdr7c
      tx7c0 =
        emptyTx
          { inputs = [threadIn nm7c (stepDatum none)]
          , referenceInputs = [hubRefIn, blockRefIn hdr7c] <> ins7c <> rawChunkIns16k
          , outputs = [nextOut nextHash nm7c (stepDatum (some (Constr 0 [Constr 0 []])))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          }
      idxs7c = List [I (refAtIdx tx7c0 r) | r <- r7c]
      claim7c = Constr 0 [Constr 0 [], B root7c, B key32, B vh16k, idxs7c]
      red7c =
        Constr
          1
          [ Constr
              3
              [ I (inputAt tx7c0), I 0, I 0, I 0, I (refAtIdx tx7c0 hubRef), I (refAtIdx tx7c0 blockRef)
              , B key32, B vh16k, B root7c, Constr 1 [Constr 0 [idxs7c]], List [I (refAtIdx tx7c0 r) | r <- rawChunkRefs16k]
              ]
          ]
      tx7cFull = spendTxWith (tx7c0 {redeemers = [(chunkPurpose, claim7c)]}) red7c
      -- 7d: Arm 3 subArm 1 (streaming Blake2b Start) on 16,385 B deposits_root leaf + 64-depth Branch MPF
      (cv16, cur16) = advanceBlake2b256 initialChaining256 0 16_385 (BS.take 128 leaf16k)
      st7d1 = Constr 1 [B vh16k, B cv16, I cur16, I 16_385]
      tx7d0 =
        emptyTx
          { inputs = [threadIn nm7c (stepDatum none)]
          , referenceInputs = [hubRefIn, blockRefIn hdr7c] <> ins7c
          , outputs = [nextOut ownScript nm7c (stepDatum (some st7d1))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          }
      idxs7d = List [I (refAtIdx tx7d0 r) | r <- r7c]
      claim7d = Constr 0 [Constr 0 [], B root7c, B key32, B vh16k, idxs7d]
      red7d =
        Constr
          1
          [ Constr
              3
              [ I (inputAt tx7d0), I 0, I 1, I 0, I (refAtIdx tx7d0 hubRef), I (refAtIdx tx7d0 blockRef)
              , B key32, B vh16k, B root7c, Constr 1 [Constr 0 [idxs7d]], I 16_385, B (BS.take 128 leaf16k)
              ]
          ]
      tx7dFull = spendTxWith (tx7d0 {redeemers = [(chunkPurpose, claim7d)]}) red7d
      -- 7e: Arm 3 subArm 2 (ref-input inline Data, zero UPLC CBOR parse) on ~15,175 B / 512-node malformed deposits_root leaf + 64-depth MPF
      -- 504 ByteStrings of 28 B + 8 outer nodes = 512 Plutus Data nodes, ~15,175 B serialized, invalid l2_network_id = 2!
      bigBadData =
        Constr
          0
          [ Constr 0 [Constr 0 [B (hash28 0x11)], Constr 1 []]
          , I 2 -- invalid network id (only 0 or 1 valid)
          , Constr 0 [List (replicate 504 (B (bytes 28 0xab)))]
          ]
      bigBadBytes = serialise bigBadData
      vhBigBad = blake256 bigBadBytes
      dataRef = refAt 0x65 0
      dataRefIn = TxInInfo dataRef (TxOut wallet (adaValue 2_000_000) (inline bigBadData) Nothing)
      (n7e, r7e, ins7e) = mpfChunkRefs 73
      root7e = mkBranch64Root key32 bigBadBytes n7e
      hdr7e = mkHeaderFor 3 root7e
      nm7e = threadNameFor cat4 hdr7e
      tx7e0 =
        emptyTx
          { inputs = [threadIn nm7e (stepDatum none)]
          , referenceInputs = [hubRefIn, blockRefIn hdr7e, dataRefIn] <> ins7e
          , outputs = [nextOut nextHash nm7e (stepDatum (some (Constr 0 [Constr 0 []])))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          }
      idxs7e = List [I (refAtIdx tx7e0 r) | r <- r7e]
      claim7e = Constr 0 [Constr 0 [], B root7e, B key32, B vhBigBad, idxs7e]
      red7e =
        Constr
          1
          [ Constr
              3
              [ I (inputAt tx7e0), I 0, I 2, I 0, I (refAtIdx tx7e0 hubRef), I (refAtIdx tx7e0 blockRef)
              , B key32, B vhBigBad, B root7e, Constr 1 [Constr 0 [idxs7e]], I (refAtIdx tx7e0 dataRef)
              ]
          ]
      tx7eFull = spendTxWith (tx7e0 {redeemers = [(chunkPurpose, claim7e)]}) red7e
   in [ runMatrixCase
          "da_hash_preimage"
          "DirA"
          "step_01 Arm 2 streaming Start 32,769B leaf + 64-depth MPF + mpf_chunked_verify"
          tx7aFull
          [ spendRun "fraud_proofs/da_hash_preimage/step_01.main.spend" params tx7aFull
          , chunkVerifyRun tx7aFull
          ]
      , runMatrixCase
          "da_hash_preimage"
          "DirA"
          "step_01 Arm 2 streaming Step (256B = 2 blocks) on 32,769B leaf"
          tx7bFull
          [spendRun "fraud_proofs/da_hash_preimage/step_01.main.spend" params tx7bFull]
      , runMatrixCase
          "da_hash_preimage"
          "DirA"
          "step_01 Arm 3 subArm 0 (chunked 16,385B deposits leaf) + 64-depth MPF + mpf_chunked_verify"
          tx7cFull
          [ spendRun "fraud_proofs/da_hash_preimage/step_01.main.spend" params tx7cFull
          , chunkVerifyRun tx7cFull
          ]
      , runMatrixCase
          "da_hash_preimage"
          "DirA"
          "step_01 Arm 3 subArm 1 (streaming Start 16,385B deposits) + 64-depth MPF + mpf_chunked_verify"
          tx7dFull
          [ spendRun "fraud_proofs/da_hash_preimage/step_01.main.spend" params tx7dFull
          , chunkVerifyRun tx7dFull
          ]
      , runMatrixCase
          "da_hash_preimage"
          "DirA"
          "step_01 Arm 3 subArm 2 (~15KB 512-node inline Data) + 64-depth MPF + mpf_chunked_verify"
          tx7eFull
          [ spendRun "fraud_proofs/da_hash_preimage/step_01.main.spend" params tx7eFull
          , chunkVerifyRun tx7eFull
          ]
      ]

-- =============================================================================
-- 8 & 9. canonical_decodability & committed_field_shape
-- =============================================================================

-- | Build a normal tx fixture whose field @fIdx@ commits to arbitrary raw @preimage@ bytes.
mkCustomFieldNormal :: Integer -> ByteString -> (ByteString, ByteString)
mkCustomFieldNormal fIdx preimage =
  let comm = blake256 preimage
      h i = if i == fIdx then comm else bytes 32 (0x30 + fromInteger i)
      bodyCbor =
        "\x8c"
          <> h32 (h 0) <> h32 (h 1) <> h32 (h 2)
          <> "\x18\xc8\x20\x20"
          <> h32 (h 3) <> h32 (h 4) <> h32 (h 5)
          <> h32 emptySih <> h32 emptySih <> "\x00"
      tid = blake256 ("MidgardNativeTxBodyV1\x01" <> bodyCbor)
      wsCbor = "\x83" <> h32 (h 7) <> h32 (h 6) <> h32 (h 8)
      compact = "\x84\x01" <> bodyCbor <> h32 (blake256 wsCbor) <> "\x00"
      lensCbor = "\x89" <> BS.replicate 9 0
      src = serialise (Constr 0 [B tid, Constr 0 [B compact, B wsCbor, B lensCbor]])
   in (tid, src)

envelopeWalkRow ::
  String ->
  String ->
  Text ->
  [Word8] ->
  Int ->
  Integer ->
  ByteString ->
  ByteString ->
  Data ->
  TestTree
envelopeWalkRow fam scen title cat4 seed fIdx preimage outTarget outState =
  let (tid, src) = mkCustomFieldNormal fIdx preimage
      (neighs, mpfRefs, mpfIns) = mpfChunkRefs seed
      txRoot = mkBranch64Root tid src neighs
      hdr = headerDataFor txRoot 1 emptyRoot 0
      nm = threadNameFor cat4 hdr
      (cRef, chRefs, t3Ins) = tier3FieldRefs 0x60 tid fIdx preimage
      tx0 =
        emptyTx
          { inputs = [threadIn nm (stepDatum none)]
          , referenceInputs = [hubRefIn, blockRefIn hdr] <> mpfIns <> t3Ins
          , outputs = [nextOut outTarget nm (stepDatum (some outState))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          }
      mpfIdxs = List [I (refAtIdx tx0 r) | r <- mpfRefs]
      claimMpf = Constr 0 [Constr 0 [], B txRoot, B tid, B (blake256 src), mpfIdxs]
      incl =
        Constr
          1
          [ Constr
              0
              [ I (inputAt tx0), I 0, I (refAtIdx tx0 hubRef), I (refAtIdx tx0 blockRef)
              , B tid, B src, B txRoot, mpfIdxs
              ]
          ]
      fieldClaim = Constr 0 [I fIdx, tier3Carriage tx0 cRef chRefs]
      txFull = spendTxWith (tx0 {redeemers = [(chunkPurpose, claimMpf)]}) (Constr 1 [Constr 0 [incl, fieldClaim]])
      params = [B nextHash, B (symbolBytes threadCs), B hubHash, B fpPolicy]
   in runMatrixCase
        fam
        "DirA"
        scen
        txFull
        [ spendRun title params txFull
        , chunkVerifyRun txFull
        ]

canonicalAndShapeRows :: [TestTree]
canonicalAndShapeRows =
  let -- 32,768 B field with 32,765 empty 1-byte items (0x40): max 1,000-item batch!
      -- After 1,000 items: remaining = 31,765, offset = 3 + 1000 = 1,003 -> self-loops to ownScript!
      pre32kMany = arrayHeader 32_765 <> BS.replicate 32_765 0x40
      (tidMany2, _) = mkCustomFieldNormal 2 pre32kMany
      (tidMany0, _) = mkCustomFieldNormal 0 pre32kMany
      -- 32,769 B oversized single-item field (1 + 3 + 32,765 = 32,769 B) -> Verdict 2 (field_byte_bound) at nextHash!
      pre32769 = "\x81\x59" <> be 2 32_765 <> BS.replicate 32_765 0xaa
      (tidOver, _) = mkCustomFieldNormal 2 pre32769
   in [ envelopeWalkRow
          "canonical_decodability"
          "step_01 32,768B Tier-3 max 1000-item batch + 64-depth MPF + mpf_chunked_verify"
          "fraud_proofs/canonical_decodability/step_01.main.spend"
          [0, 0, 0, 0x11]
          81
          2
          pre32kMany
          ownScript
          (Constr 0 [B tidMany2, I 2, I 31_765, I 1_003])
      , envelopeWalkRow
          "committed_field_shape"
          "step_01 32,769B oversized Tier-3 -> Verdict 2 + 64-depth MPF + mpf_chunked_verify"
          "fraud_proofs/committed_field_shape/step_01.main.spend"
          [0, 0, 0, 0x12]
          91
          2
          pre32769
          nextHash
          (Constr 0 [B tidOver, I 2, I 2])
      , envelopeWalkRow
          "committed_field_shape"
          "step_01 32,768B Tier-3 field 0 max 1000-item batch + 64-depth MPF + mpf_chunked_verify"
          "fraud_proofs/committed_field_shape/step_01.main.spend"
          [0, 0, 0, 0x12]
          92
          0
          pre32kMany
          ownScript
          (Constr 0 [B tidMany0, I 0, I 31_765, I 1_003])
      ]

-- =============================================================================
-- 10. field_item_width_illegal
-- =============================================================================

fiwiRows :: [TestTree]
fiwiRows =
  let cat4 = [0, 0, 0, 0x01 :: Word8]
      fKeyBs = serialise (Constr 0 [B (bytes 32 0x74), I 33])
      -- 32,768 B Tier-3 field 2 with illegal 16,385 B output at index 0 + 16,376 B output at index 1
      badOut16385 = bytes 16_385 0xaa
      padOut16376 = bytes 16_376 0xbb
      txOverOut = mkTxFixture baseBody {bOutputs = [badOut16385, padOut16376]}
      compactViewD tf isNorm = Constr 0 [tf.tfBodyData, B tf.tfWitnessSetHash, if isNorm then some (I 0) else none]
      -- 10a: Dir A step_01 64-depth Branch MPF + mpf_chunked_verify
      st1A = Constr 0 [acceptedSubject txOverOut.tfTxId, I 2, I 0, compactViewD txOverOut True]
      (tx10, incl1, _) = accepted64Tx cat4 101 txOverOut none st1A
      tx1Full = spendTxWith tx10 (Constr 1 [Constr 0 [acceptedSourceArg incl1, I 2, I 0]])
      -- 10b: Dir A step_02 32,768 B Tier-3 field 2 + FieldGrammarCertificateV1 -> illegal 16,385 B item 0
      step2Params = [B terminalHash, B (symbolBytes threadCs), B fpPolicy, B grammarPolicy]
      f2 = txOverOut.tfFields !! 2
      (cRefA, chRefsA, t3InsA) = tier3FieldRefs 0x60 txOverOut.tfTxId 2 f2
      gRefA = refAt 0x62 0
      gInA = TxInInfo gRefA (grammarCertOut txOverOut.tfTxId 2 [badOut16385, padOut16376])
      nm2A = BS.pack cat4 <> hash28 0x35
      tx2A0 =
        emptyTx
          { inputs = [threadIn nm2A (stepDatum (some st1A))]
          , referenceInputs = gInA : t3InsA
          , outputs = [nextOut terminalHash nm2A (stepDatum (some (Constr 0 [acceptedSubject txOverOut.tfTxId, I 2, I 0, Constr 1 [boolD False]])))]
          , signatories = [prover]
          }
      open2A = bodyOpening txOverOut.tfCompactNormal (tier3Carriage tx2A0 cRefA chRefsA)
      tx2AFull = spendTxWith tx2A0 (Constr 1 [Constr 0 [I (inputAt tx2A0), I 0, some open2A, some (I (refAtIdx tx2A0 gRefA))]])
      -- 10c: Dir B step_02 32,763 B Tier-3 field 0 (819 legal spend inputs) -> item 818 legal (refutes FIWI(0, 818))
      forSubB = forcedSubject txInputs819.tfTxId fKeyBs (Just (Constr 1 [I 0, I 818]))
      f0 = txInputs819.tfFields !! 0
      (cRefB, chRefsB, t3InsB) = tier3FieldRefs 0x60 txInputs819.tfTxId 0 f0
      nm2B = BS.pack cat4 <> hash28 0x36
      tx2B0 =
        emptyTx
          { inputs = [threadIn nm2B (stepDatum (some (Constr 0 [forSubB, I 0, I 818, compactViewD txInputs819 False])))]
          , referenceInputs = t3InsB
          , outputs = [nextOut terminalHash nm2B (stepDatum (some (Constr 0 [forSubB, I 0, I 818, Constr 1 [boolD True]])))]
          , signatories = [prover]
          }
      open2B = bodyOpening txInputs819.tfCompactForced (tier3Carriage tx2B0 cRefB chRefsB)
      tx2BFull = spendTxWith tx2B0 (Constr 1 [Constr 0 [I (inputAt tx2B0), I 0, some open2B, none]])
      -- 10d: Dir B step_03 compound fault (illegal field 2 beats Phase-0 later reason field 7) + fraud_proof.mint
      forCompSub = forcedSubject txOverOut.tfTxId fKeyBs (Just (Constr 0 [I 7]))
      nm3 = BS.pack cat4 <> hash28 0x37
      tx30 = finalizeBaseTx nm3 (some (Constr 0 [forCompSub, I 2, I 0, Constr 1 [boolD False]])) []
      tx3Full = spendTxWith tx30 (Constr 1 [Constr 0 [I (inputAt tx30), I (outputAtAddr roles.proofAddress tx30), I (redeemerAt tx30 (Minting roles.proofPolicy))]])
      step3Params = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes roles.threadPolicy)]
   in [ runMatrixCase
          "field_item_width_illegal"
          "DirA"
          "step_01 64-depth Branch MPF + mpf_chunked_verify"
          tx1Full
          [ spendRun "fraud_proofs/field_item_width_illegal/step_01.main.spend" (step1Params threadCs) tx1Full
          , chunkVerifyRun tx1Full
          ]
      , runMatrixCase
          "field_item_width_illegal"
          "DirA"
          "step_02 32,768B Tier-3 field 2 (16,385B illegal output) + grammar cert"
          tx2AFull
          [spendRun "fraud_proofs/field_item_width_illegal/step_02.main.spend" step2Params tx2AFull]
      , runMatrixCase
          "field_item_width_illegal"
          "DirB"
          "step_02 32,763B Tier-3 field 0 (819 spend inputs, item 818 legal)"
          tx2BFull
          [spendRun "fraud_proofs/field_item_width_illegal/step_02.main.spend" step2Params tx2BFull]
      , runMatrixCase
          "field_item_width_illegal"
          "DirB"
          "step_03 compound fault (field 2 beats field 7) + fraud_proof.mint"
          tx3Full
          [ spendRun "fraud_proofs/field_item_width_illegal/step_03.main.spend" step3Params tx3Full
          , fraudMintRun tx3Full
          ]
      ]

-- =============================================================================
-- 11. field_preimage_length_mismatch
-- =============================================================================

fplmRows :: [TestTree]
fplmRows =
  let cat4 = [0, 0, 0, 0x00 :: Word8]
      step2Params = [B terminalHash, B (symbolBytes threadCs), B fpPolicy]
      step3Params = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes roles.threadPolicy)]
      mkOversizedSrc fIdx payload declByte =
        let comm = blake256 payload
            h i = if i == fIdx then comm else bytes 32 (0x30 + fromInteger i)
            bodyCbor =
              "\x8c"
                <> h32 (h 0) <> h32 (h 1) <> h32 (h 2)
                <> "\x18\xc8\x20\x20"
                <> h32 (h 3) <> h32 (h 4) <> h32 (h 5)
                <> h32 emptySih <> h32 emptySih <> "\x00"
            tid = blake256 ("MidgardNativeTxBodyV1\x01" <> bodyCbor)
            wsCbor = "\x83" <> h32 (h 7) <> h32 (h 6) <> h32 (h 8)
            compact = "\x84\x01" <> bodyCbor <> h32 (blake256 wsCbor) <> "\x00"
            lensCbor = "\x89" <> mconcat [if i == fIdx then declByte else "\x00" | i <- [0 .. 8 :: Integer]]
            src = serialise (Constr 0 [B tid, Constr 0 [B compact, B wsCbor, B lensCbor]])
         in (tid, src, comm)
      -- 11a: Dir A step_02_accepted Arm 0 on 32,768 B Tier-3 certified field 2
      pay32768 = txTier3Out32k.tfFields !! 2
      (tid32k, src32k, _) = mkOversizedSrc 2 pay32768 "\x18\x28" -- decl = 40
      sub32k = acceptedSubject tid32k
      (cRef32k, chRefs32k, t3Ins32k) = tier3FieldRefs 0x60 tid32k 2 pay32768
      nmA1 = BS.pack cat4 <> hash28 0x37
      txA10 =
        emptyTx
          { inputs = [threadIn nmA1 (stepDatum (some (Constr 0 [sub32k, B src32k])))]
          , referenceInputs = t3Ins32k
          , outputs = [nextOut terminalHash nmA1 (stepDatum (some (Constr 0 [sub32k, I 2, I 40, I 32_768])))]
          , signatories = [prover]
          }
      txA1Full = spendTxWith txA10 (Constr 1 [Constr 0 [I (inputAt txA10), I 0, Constr 0 [I 2, tier3Carriage txA10 cRef32k chRefs32k]]])
      -- 11b: Dir A step_02_accepted Arm 0 on 32,769 B oversized Tier-3 certified field 2
      pay32769 = BS.pack (take 32_769 (cycle [0x42, 0x99, 0x17, 0xe1]))
      (tidOver, srcOver, _) = mkOversizedSrc 2 pay32769 "\x18\x28"
      subOver = acceptedSubject tidOver
      (cRefOver, chRefsOver, t3InsOver) = tier3FieldRefs 0x60 tidOver 2 pay32769
      nmA2 = BS.pack cat4 <> hash28 0x38
      txA20 =
        emptyTx
          { inputs = [threadIn nmA2 (stepDatum (some (Constr 0 [subOver, B srcOver])))]
          , referenceInputs = t3InsOver
          , outputs = [nextOut terminalHash nmA2 (stepDatum (some (Constr 0 [subOver, I 2, I 40, I 32_769])))]
          , signatories = [prover]
          }
      txA2Full = spendTxWith txA20 (Constr 1 [Constr 0 [I (inputAt txA20), I 0, Constr 0 [I 2, tier3Carriage txA20 cRefOver chRefsOver]]])
      -- 11c: Dir A step_02_accepted Arm 1 streaming Blake2b Start on 65,536 B oversized field 2
      pay64k = BS.pack (take 65_536 (cycle [0x01, 0x23, 0x45, 0x67]))
      (tid64k, src64k, comm64k) = mkOversizedSrc 2 pay64k "\x18\x28"
      sub64k = acceptedSubject tid64k
      (cv64, cur64) = advanceBlake2b256 initialChaining256 0 65_536 (BS.take 128 pay64k)
      nmA3 = BS.pack cat4 <> hash28 0x39
      txA30 =
        emptyTx
          { inputs = [threadIn nmA3 (stepDatum (some (Constr 0 [sub64k, B src64k])))]
          , outputs = [nextOut ownScript nmA3 (stepDatum (some (Constr 2 [sub64k, I 2, I 40, B comm64k, B cv64, I cur64, I 65_536])))]
          , signatories = [prover]
          }
      txA3Full = spendTxWith txA30 (Constr 1 [Constr 1 [I (inputAt txA30), I 0, I 2, I 65_536, B (BS.take 128 pay64k)]])
      -- 11d: Dir B step_02_forced on 32,768 B Tier-3 field 2 (64-depth inline MPF, refuting FieldPreimageLengthMismatch(2))
      fKey = Constr 0 [B (bytes 32 0x74), I 36]
      fKeyBs = serialise fKey
      (fRootB, fMemB) = forced64Membership 111 fKey (forcedLeaf txTier3Out32k (Just (Constr 0 [I 2])))
      hdrB = headerDataFor emptyRoot 0 fRootB 1
      nmB = threadNameFor cat4 hdrB
      subForB = forcedSubject txTier3Out32k.tfTxId fKeyBs (Just (Constr 0 [I 2]))
      (cRefB, chRefsB, t3InsB) = tier3FieldRefs 0x60 txTier3Out32k.tfTxId 2 pay32768
      txB0 =
        emptyTx
          { inputs = [threadIn nmB (stepDatum (some (Constr 1 [])))]
          , referenceInputs = t3InsB
          , outputs = [nextOut terminalHash nmB (stepDatum (some (Constr 0 [subForB, I 2, I 32_768, I 32_768])))]
          , signatories = [prover]
          }
      txBFull = spendTxWith txB0 (Constr 1 [Constr 1 [I (inputAt txB0), I 0, hdrB, fMemB, Constr 0 [I 2, tier3Carriage txB0 cRefB chRefsB]]])
      -- 11e: Dir B step_03 + fraud_proof.mint
      txB30 = finalizeBaseTx nmB (some (Constr 0 [subForB, I 2, I 32_768, I 32_768])) []
      txB3Full = spendTxWith txB30 (Constr 1 [Constr 0 [I (inputAt txB30), I (outputAtAddr roles.proofAddress txB30), I (redeemerAt txB30 (Minting roles.proofPolicy))]])
   in [ runMatrixCase
          "field_preimage_length_mismatch"
          "DirA"
          "step_02_accepted Arm 0 32,768B Tier-3 certified"
          txA1Full
          [spendRun "fraud_proofs/field_preimage_length_mismatch/step_02_accepted.main.spend" step2Params txA1Full]
      , runMatrixCase
          "field_preimage_length_mismatch"
          "DirA"
          "step_02_accepted Arm 0 32,769B oversized Tier-3 certified"
          txA2Full
          [spendRun "fraud_proofs/field_preimage_length_mismatch/step_02_accepted.main.spend" step2Params txA2Full]
      , runMatrixCase
          "field_preimage_length_mismatch"
          "DirA"
          "step_02_accepted Arm 1 streaming Blake2b Start 65,536B oversized"
          txA3Full
          [spendRun "fraud_proofs/field_preimage_length_mismatch/step_02_accepted.main.spend" step2Params txA3Full]
      , runMatrixCase
          "field_preimage_length_mismatch"
          "DirB"
          "step_02_forced 32,768B Tier-3 + 64-depth inline MPF"
          txBFull
          [spendRun "fraud_proofs/field_preimage_length_mismatch/step_02_forced.main.spend" step2Params txBFull]
      , runMatrixCase
          "field_preimage_length_mismatch"
          "DirB"
          "step_03 finalizer + fraud_proof.mint"
          txB3Full
          [ spendRun "fraud_proofs/field_preimage_length_mismatch/step_03.main.spend" step3Params txB3Full
          , fraudMintRun txB3Full
          ]
      ]

-- =============================================================================
-- 12. zero_input
-- =============================================================================

zeroInputRows :: [TestTree]
zeroInputRows =
  let cat4 = [0, 0, 0, 5 :: Word8]
      zeroTx = mkTxFixture baseBody {bInputs = []}
      -- Dir A step_01: 64-depth all-Branch MPF + mpf_chunked_verify
      (txA0, inclA, _) = accepted64Tx cat4 121 zeroTx none (Constr 0 [acceptedSubject zeroTx.tfTxId])
      txAFull = spendTxWith txA0 (Constr 1 [Constr 0 [acceptedSourceArg inclA]])
      -- Dir B step_01: ForcedSource (EmptyInputs) with 64-depth inline MPF
      fKey = Constr 0 [B (bytes 32 0x70), I 7]
      fKeyBs = serialise fKey
      (fRootB, fMemB) = forced64Membership 122 fKey (forcedLeaf txInputs819 (Just (Constr 2 [])))
      hdrB = headerDataFor emptyRoot 0 fRootB 1
      forSubB = forcedSubject txInputs819.tfTxId fKeyBs (Just (Constr 2 []))
      (txB10, srcB1) = forcedContinueTx cat4 hdrB fMemB none (Constr 0 [forSubB])
      txB1Full = spendTxWith txB10 (Constr 1 [Constr 0 [srcB1]])
      -- Dir B step_02 + fraud_proof.mint: 32,763 B Tier-3 field 0 (819 spend inputs) refuting EmptyInputs
      f0 = txInputs819.tfFields !! 0
      (cRef0, chRefs0, t3Ins0) = tier3FieldRefs 0x60 txInputs819.tfTxId 0 f0
      nm2 = BS.pack cat4 <> hash28 0x5a
      txB20 = finalizeBaseTx nm2 (some (Constr 0 [forSubB])) t3Ins0
      open0 = bodyOpening txInputs819.tfCompactForced (tier3Carriage txB20 cRef0 chRefs0)
      redB2 = Constr 1 [Constr 0 [I (inputAt txB20), I (outputAtAddr roles.proofAddress txB20), I (redeemerAt txB20 (Minting roles.proofPolicy)), open0]]
      txB2Full = spendTxWith txB20 redB2
   in [ runMatrixCase
          "zero_input"
          "DirA"
          "step_01 64-depth Branch MPF + mpf_chunked_verify"
          txAFull
          [ spendRun "fraud_proofs/zero_input/step_01.main.spend" (step1Params threadCs) txAFull
          , chunkVerifyRun txAFull
          ]
      , runMatrixCase
          "zero_input"
          "DirB"
          "step_01 ForcedSource (EmptyInputs) 64-depth inline MPF"
          txB1Full
          [spendRun "fraud_proofs/zero_input/step_01.main.spend" (step1Params threadCs) txB1Full]
      , runMatrixCase
          "zero_input"
          "DirB"
          "step_02 32,763B Tier-3 field 0 (819 inputs) + fraud_proof.mint"
          txB2Full
          [ spendRun "fraud_proofs/zero_input/step_02.main.spend" (step2FinalParams roles) txB2Full
          , fraudMintRun txB2Full
          ]
      ]

-- =============================================================================
-- 13. l2_tx_mistag
-- =============================================================================

l2TxMistagRows :: [TestTree]
l2TxMistagRows =
  let cat4 = [0, 0, 0, 7 :: Word8]
      txMistag = mkTxFixture baseBody {bValidityCode = 1}
      (tx0, incl, _) = accepted64Tx cat4 131 txMistag none (Constr 0 [B txMistag.tfTxId, I 1])
      txFull = spendTxWith tx0 (Constr 1 [incl])
   in [ runMatrixCase
          "l2_tx_mistag"
          "DirA"
          "step_01 validity_code=1 64-depth Branch MPF + mpf_chunked_verify"
          txFull
          [ spendRun "fraud_proofs/l2_tx_mistag/step_01.main.spend" (step1Params threadCs) txFull
          , chunkVerifyRun txFull
          ]
      ]

-- =============================================================================
-- 14. mpf_chunked_proof
-- =============================================================================

mpfChunkedProofRows :: [TestTree]
mpfChunkedProofRows =
  let chalHash = hash28 0x88
      chalCs = cs chalHash
      chalParams = [B hubHash]
      chalLovelace = 50_000_000 :: Integer
      spentChalRef = TxOutRef (TxId (toBuiltin (blake256 "matrix-spent-chal"))) 0
      threadNonce = blake256 (serialise (toData ownRef))
      proverBs = case prover of PubKeyHash b -> fromBuiltin b
      hdrHash = hash28 0x5a
      -- 38-byte variable-length outref target_key (exercising relaxed 0 < len key rule)
      outRefKey = inputItem (bytes 32 0xaa) 42
      valBytes = "mpf-64-depth-target-value"
      valHash = blake256 valBytes
      mkCase label modeTag seed =
        let (neighs, cRefs, cIns) = mpfChunkRefs seed
            expRoot = if modeTag == 0 then mkBranch64Root outRefKey valBytes neighs else mkBranch64NonMemRoot outRefKey neighs
            chalDat = Constr 0 [B proverBs, B hdrHash, Constr 2 [], B outRefKey, B valHash, B expRoot, I 1, Constr modeTag []]
            chalVal = value chalLovelace [(chalCs, tn threadNonce, 1)]
            chalIn = TxInInfo spentChalRef (TxOut (scriptAddress chalHash) chalVal (inline chalDat) Nothing)
            rewardOut = TxOut (Address (PubKeyCredential prover) Nothing) (adaValue chalLovelace) NoOutputDatum Nothing
            tx0 =
              emptyTx
                { inputs = [chalIn]
                , referenceInputs = cIns
                , outputs = [rewardOut]
                , mint = [(chalCs, tn threadNonce, -1)]
                }
            chalInIdx = maybe 0 toInteger (elemIndex spentChalRef (txInInfoOutRef <$> txInfoInputs (txInfo tx0)))
            spendRed = Constr 0 [List [I (refAtIdx tx0 r) | r <- cRefs]]
            burnRed = Constr 1 [I chalInIdx]
            txFull = tx0 {redeemers = [(Spending spentChalRef, spendRed), (Minting chalCs, burnRed)]}
         in runMatrixCase
              "mpf_chunked_proof"
              "DirA"
              label
              txFull
              [ ScriptRun "fraud_proofs/mpf_chunked_proof/challenge.main.spend" chalParams (spendingContext txFull spentChalRef)
              , ScriptRun "fraud_proofs/mpf_chunked_proof/challenge.main.mint" chalParams (mintingContext txFull chalCs)
              ]
   in [ mkCase "challenge.spend + BurnChallenge 64-depth all-Branch Membership (38B key)" 0 141
      , mkCase "challenge.spend + BurnChallenge 64-depth all-Branch NonMembership (38B key)" 1 142
      ]

-- Test tree -------------------------------------------------------------------

tests :: TestTree
tests =
  testGroup
    "AdversarialMatrix.Slice1 (families 1..14)"
    ( concat
        [ minFeeRows
        , networkIdRows
        , minAdaRows
        , invalidRangeRows
        , toncRows
        , roncRows
        , daHashPreimageRows
        , canonicalAndShapeRows
        , fiwiRows
        , fplmRows
        , zeroInputRows
        , l2TxMistagRows
        , mpfChunkedProofRows
        ]
    )
