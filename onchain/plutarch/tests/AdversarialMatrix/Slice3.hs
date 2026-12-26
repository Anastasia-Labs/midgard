{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Wave-1.5 single-party adversarial worst-case ExUnits & L1 tx-size matrix
for Slice-3 fault-proof families (families 28–41):

28. @observer_order_invalid@
29. @observers_forbidden_on_untagged_network@
30. @output_reference_script_decoding@
31. @distinct_asset_accumulation_limit@
32. @mint_declared_asset_limit@
33. @mint_item_non_canonical@
34. @script_integrity_hash_missing@
35. @script_integrity_hash_mismatch@
36. @witness_script_decoding@
37. @redeemer_canonicity@
38. @execution_source_script_decoding@
39. @missing_script_source@
40. @missing_redeemer@
41. @unused_redeemer@

Every row sums CPU and memory across ALL Plutus scripts co-executing in the
same L1 transaction (spend validator + @mpf_chunked_verify.verify.withdraw@ /
@computation_thread.mint.mint@ / @fraud_proof.mint.mint@) and asserts
strict Conway L1 compliance (@CPU < 10B@, @MEM < 14M@, @estTxBytes < 16,384 B@).
-}
module AdversarialMatrix.Slice3 (tests) where

import AdversarialMatrix.Common (
  ScriptRun (..),
  blake256,
  mkBranch64Neighbors,
  mkBranch64Root,
  mkBranch64StepChunks,
  runMatrixCase,
 )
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
  split,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.MintDeclaredAssetLimit qualified as MDAL
import Midgard.FaultProof.MintItemNonCanonical qualified as MINC
import Midgard.FaultProof.OutputReferenceScriptDecoding qualified as ORSD
import Midgard.FaultProof.RedeemerCanonicity qualified as RC
import Midgard.FaultProof.ScriptIntegrityHashMismatch qualified as SIHMis
import Midgard.FaultProof.ScriptIntegrityHashMissing qualified as SIHMiss
import Midgard.FaultProof.WitnessScriptDecoding qualified as WSD
import Midgard.Lib.ScriptLanguageViews (canonicalCostModelView)
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  Data (..),
  PubKeyHash (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TxInInfo (..),
  TxOut (..),
  toBuiltin,
  toData,
 )
import Test.Tasty (TestTree, testGroup)
import Testing.Tx (Tx (..), adaValue, emptyTx, mintingContext, rewardingContext, spendingContext, value)
import Validators.FaultProofs.ScriptDecodingModel (
  FrameM (..),
  StructCtrlM (..),
  boundedItemCommM,
  cborBytesM,
  cborUintM,
  decodePolicy,
  decodeRecRef,
  decodeRecordRefIn,
  encodeStructCtrlM,
  frameDataM,
  hashFrameM,
  orsdBoundData,
  orsdCtrlData,
  orsdInitialCtrlData,
  orsdOutputStateData,
  orsdScanStateData,
  plutusV3Item,
  scriptedOutputBytes,
  sigNativeItem,
  wsBoundData,
  wsStateData,
 )
import Validators.FaultProofs.StepCases (
  Roles (..),
  bytes,
  inline,
  none,
  ownRef,
  prover,
  refAt,
  roles,
  some,
  stepDatum,
 )
import Validators.FaultProofs.SubjectFixture (
  BodySpec (..),
  TxFixture (..),
  acceptedSourceArg,
  acceptedSubject,
  baseBody,
  blake224,
  blockRef,
  bodyOpening,
  boolD,
  countedRoot,
  cs,
  emptyRoot,
  emptySih,
  finalizeBaseTx,
  forcedLeaf,
  forcedSourceArg,
  forcedSubject,
  fpPolicy,
  grammarCertOut,
  grammarPolicy,
  grammarRef,
  h32,
  hash28,
  headerDataFor,
  hubHash,
  hubRef,
  inputAt,
  inputItem,
  mkTxFixture,
  nextHash,
  nextOut,
  nonEmptySih,
  outputAtAddr,
  ownScript,
  redeemerAt,
  refAtIdx,
  scanHash,
  scriptAddress,
  serialise,
  singleLeafRoot,
  sqHash,
  step1Params,
  symbolBytes,
  terminalHash,
  threadCs,
  threadIn,
  threadNameFor,
  tn,
  witnessOpening,
 )

-- Shared L1 execution & carriage helpers --------------------------------------

chunkCred :: Credential
chunkCred = ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))

chunkPurp :: ScriptPurpose
chunkPurp = Rewarding chunkCred

catalogueHash :: ByteString
catalogueHash = hash28 0xca

threadMintParams :: [Data]
threadMintParams = [B catalogueHash, B hubHash]

fraudMintParams :: [Data]
fraudMintParams = [B (symbolBytes roles.threadPolicy)]

finalizerParams :: [Data]
finalizerParams = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes roles.threadPolicy)]

-- | Single-script spend step matrix row.
spendRow :: String -> String -> String -> Text -> [Data] -> Tx -> Data -> TestTree
spendRow fam dir scen title params tx spendRed =
  let tx' = tx {redeemers = (Spending ownRef, spendRed) : tx.redeemers}
   in runMatrixCase fam dir scen tx' [ScriptRun title params (spendingContext tx' ownRef)]

-- | Continuing thread transaction with optional reference inputs.
contTx :: ByteString -> [TxInInfo] -> Data -> ByteString -> Data -> Tx
contTx name refs inSt target outSt =
  emptyTx
    { inputs = [threadIn name (stepDatum (some inSt))]
    , referenceInputs = refs
    , outputs = [nextOut target name (stepDatum (some outSt))]
    , signatories = [prover]
    }

-- | Finalizing transaction co-executing terminal spend + thread burn + fraud-proof mint.
finalizeRow ::
  String ->
  String ->
  String ->
  Text ->
  [Data] ->
  ByteString ->
  Data ->
  [TxInInfo] ->
  (Integer -> Integer -> Integer -> Data) ->
  TestTree
finalizeRow fam dir scen title params name finalSt refs mkSpendRed =
  let base = finalizeBaseTx name (some finalSt) refs
      spendRed = mkSpendRed (inputAt base) (outputAtAddr roles.proofAddress base) (redeemerAt base (Minting roles.proofPolicy))
      tx' = base {redeemers = (Spending ownRef, spendRed) : base.redeemers}
   in runMatrixCase
        fam
        dir
        scen
        tx'
        [ ScriptRun title params (spendingContext tx' ownRef)
        , ScriptRun "computation_thread.mint.mint" threadMintParams (mintingContext tx' roles.threadPolicy)
        , ScriptRun "fraud_proof.mint.mint" fraudMintParams (mintingContext tx' roles.proofPolicy)
        ]

-- | Hub oracle & block node reference inputs (matching 'SubjectFixture').
hubRefInM :: TxInInfo
hubRefInM =
  TxInInfo hubRef $
    TxOut
      (scriptAddress hubHash)
      (value 2_000_000 [(cs hubHash, tn "MIDGARD_HUB_ORACLE", 1)])
      (inline (Constr 0 hubFields))
      Nothing
  where
    misc = hash28 0x58
    hubFields =
      fmap B [misc, misc, misc, misc, sqHash, misc, misc, misc, misc, misc]
        <> replicate 11 (toData (scriptAddress misc))
        <> [B misc, B misc, toData (scriptAddress misc)]

blockRefInM :: Data -> TxInInfo
blockRefInM header =
  let hHash = blake224 (serialise header)
   in TxInInfo blockRef $
        TxOut
          (scriptAddress sqHash)
          (value 2_000_000 [(cs sqHash, tn ("MBLC" <> hHash), 1)])
          (inline (Constr 0 [Constr 1 [Constr 0 [header, I 1_700_000_000_000, B (bytes 32 0xdc), none, none]], none]))
          Nothing

mpfChunkHolder :: Address
mpfChunkHolder = Address (ScriptCredential (ScriptHash (toBuiltin (hash28 0x90)))) Nothing

-- | Four 16-step @MpfProofChunk@ reference inputs at @refAt 0x60 0..3@.
mpfChunkRefIns :: [ByteString] -> [TxInInfo]
mpfChunkRefIns neighs =
  [ TxInInfo (refAt 0x60 i) (TxOut mpfChunkHolder (adaValue 2_000_000) (inline d) Nothing)
  | (i, d) <- zip [0 ..] (mkBranch64StepChunks neighs)
  ]

-- | Depth-64 inline Branch MPF proof steps list.
branch64InlineProof :: [ByteString] -> Data
branch64InlineProof neighs = List [Constr 0 [I 0, B n] | n <- neighs]

-- | Co-executing @AcceptedSource@ step_01 with 64-depth Branch MPF via @mpf_chunked_verify@.
acceptedStep01Branch64Row ::
  String ->
  String ->
  Text ->
  [Word8] ->
  Int ->
  TxFixture ->
  Data ->
  (Data -> Data) ->
  TestTree
acceptedStep01Branch64Row fam scen title cat4 seed tf outSt wrapSource =
  let neighs = mkBranch64Neighbors seed
      txPhasRoot = mkBranch64Root tf.tfTxId tf.tfNormalSource neighs
      hdr = headerDataFor txPhasRoot 1 emptyRoot 0 1_500 44 155_381
      name = threadNameFor cat4 hdr
      chunkIns = mpfChunkRefIns neighs
      refs = hubRefInM : blockRefInM hdr : chunkIns
      tx0 =
        emptyTx
          { inputs = [threadIn name (stepDatum none)]
          , referenceInputs = refs
          , outputs = [nextOut nextHash name (stepDatum (some outSt))]
          , signatories = [prover]
          , withdrawals = [(chunkCred, 0)]
          }
      chunkIdxs = [refAtIdx tx0 (refAt 0x60 i) | i <- [0 .. 3]]
      chunkClaim = Constr 0 [Constr 0 [], B txPhasRoot, B tf.tfTxId, B (blake256 tf.tfNormalSource), List (I <$> chunkIdxs)]
      incl =
        Constr
          1
          [ Constr
              0
              [ I (inputAt tx0)
              , I (outputAtAddr (scriptAddress nextHash) tx0)
              , I (refAtIdx tx0 hubRef)
              , I (refAtIdx tx0 blockRef)
              , B tf.tfTxId
              , B tf.tfNormalSource
              , B txPhasRoot
              , List (I <$> chunkIdxs)
              ]
          ]
      spendRed = wrapSource (acceptedSourceArg incl)
      tx' = tx0 {redeemers = [(Spending ownRef, spendRed), (chunkPurp, chunkClaim)]}
   in runMatrixCase
        fam
        "DirA"
        scen
        tx'
        [ ScriptRun title (step1Params threadCs) (spendingContext tx' ownRef)
        , ScriptRun "mpf_chunked_verify.verify.withdraw" [] (rewardingContext tx' chunkCred)
        ]

-- | @ForcedSource@ step_01 with genuine 64-depth inline Branch MPF proof.
forcedStep01Branch64Row ::
  String ->
  String ->
  String ->
  Text ->
  [Word8] ->
  Int ->
  TxFixture ->
  Data ->
  Maybe Data ->
  (Data -> Data) ->
  (Data -> Data) ->
  TestTree
forcedStep01Branch64Row fam dir scen title cat4 seed tf keyD mReason mkOutSt wrapSource =
  let neighs = mkBranch64Neighbors seed
      leaf = forcedLeaf tf mReason
      srcKey = serialise keyD
      fPhasRoot = mkBranch64Root srcKey (serialise leaf) neighs
      memb = Constr 0 [B fPhasRoot, keyD, leaf, branch64InlineProof neighs]
      hdr = headerDataFor emptyRoot 0 fPhasRoot 1 1_500 44 155_381
      name = threadNameFor cat4 hdr
      outSt = mkOutSt hdr
      tx0 =
        emptyTx
          { inputs = [threadIn name (stepDatum none)]
          , outputs = [nextOut nextHash name (stepDatum (some outSt))]
          , signatories = [prover]
          }
      src = forcedSourceArg (inputAt tx0) (outputAtAddr (scriptAddress nextHash) tx0) hdr memb
      tx' = tx0 {redeemers = [(Spending ownRef, wrapSource src)]}
   in runMatrixCase
        fam
        dir
        scen
        tx'
        [ScriptRun title (step1Params threadCs) (spendingContext tx' ownRef)]

-- | Tier-3 certified carriage reference inputs (@certIn@ at @0x40@ + chunks at @0x45@).
-- Caller must ensure @BS.length (tf.tfFields !! fi) > 15_148@.
tier3FieldRefs :: TxFixture -> Integer -> ([TxInInfo], Data)
tier3FieldRefs tf fi =
  let pre = tf.tfFields !! fromInteger fi
      parts = split pre
      chunkOut c = TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin (bytes 28 0x66)))) Nothing) (adaValue 2_000_000) (inline (B c)) Nothing
      chunks = [TxInInfo (refAt 0x45 i) (chunkOut c) | (i, c) <- zip [0 ..] parts]
      datum =
        Constr
          0
          [ B (bytes 28 0x66)
          , B tf.tfTxId
          , I fi
          , B (blake pre)
          , I (toInteger (BS.length pre))
          , List (B . blake <$> parts)
          ]
   in (certIn 1 datum : chunks, certifiedC 0 [1 .. toInteger (length chunks)])

-- | Independent field offset scan matching §5.1 / §10.3.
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

itemPayloadExtent :: [ByteString] -> Int -> (Integer, Integer)
itemPayloadExtent items idx =
  let offBefore = fieldOffsets items !! idx
      item = items !! idx
      itemLen = toInteger (BS.length item)
      wrapLen = toInteger (BS.length (encItem item)) - itemLen
   in (offBefore + wrapLen, itemLen)

-- | Exact 4-chunk @ChunkProofV1@ for ~15 KB items (4 chunks of 4,095 B).
boundedItemChunkProof4 :: Integer -> Integer -> ByteString -> Integer -> Data
boundedItemChunkProof4 fieldIdx itemIdx item chunkIdx =
  let split4095 s
        | BS.null s = []
        | otherwise = let (h, t) = BS.splitAt 4_095 s in h : split4095 t
      chunks = split4095 item
      hashLeaf i c =
        blake ("MidgardBoundedItemChunkV1\x85\x01" <> cborUintM fieldIdx <> cborUintM itemIdx <> cborUintM i <> cborBytesM c)
      hashBr l r = blake ("MidgardValidationMerkleBranchV1" <> l <> r)
   in case [hashLeaf i c | (i, c) <- zip [0 ..] chunks] of
        [l0, l1, l2, l3] ->
          let p01 = hashBr l0 l1
              p23 = hashBr l2 l3
              root = hashBr p01 p23
              frontierD = List [Constr 0 [I 2, B root]]
              sibs = case chunkIdx of
                0 -> [B l1, B p23]
                1 -> [B l0, B p23]
                2 -> [B l3, B p01]
                3 -> [B l2, B p01]
                _ -> error "boundedItemChunkProof4: chunkIdx out of 0..3"
           in Constr
                0
                [ I 1
                , I fieldIdx
                , I itemIdx
                , I (toInteger (BS.length item))
                , I chunkIdx
                , B (chunks !! fromInteger chunkIdx)
                , frontierD
                , List sibs
                ]
        _ -> error "boundedItemChunkProof4: item must have exactly 4 chunks"

-- Shared adversarial CBOR builders & fixtures ---------------------------------

cborHead :: Word8 -> Integer -> ByteString
cborHead major n
  | n < 24 = BS.singleton (major * 32 + fromInteger n)
  | n < 256 = BS.pack [major * 32 + 24, fromInteger n]
  | n < 65_536 = BS.singleton (major * 32 + 25) <> be 2 n
  | otherwise = BS.singleton (major * 32 + 26) <> be 4 n

cborBytes :: ByteString -> ByteString
cborBytes b = cborHead 2 (toInteger (BS.length b)) <> b

obsAt :: Int -> ByteString
obsAt i = BS.replicate 26 0x10 <> be 2 (toInteger i)

polAt :: Int -> ByteString
polAt i = BS.replicate 26 0x20 <> be 2 (toInteger i)

inpAt :: Int -> ByteString
inpAt i = inputItem (BS.replicate 30 0x11 <> be 2 (toInteger i)) 0

mintPolicy1 :: ByteString -> ByteString
mintPolicy1 pol = "\x82\x58\x1c" <> pol <> "\xa1\x40\x01"

mintDeclared :: ByteString -> Integer -> ByteString
mintDeclared pol cnt = "\x82\x58\x1c" <> pol <> cborHead 5 cnt <> "\x41\x01\x01"

-- | 1,092 observers (32,763 B Tier-3).
obs1092DirA, obs1092DirB :: [ByteString]
obs1092DirA = [obsAt i | i <- [0 .. 1090]] <> [obsAt 1090]
obs1092DirB = [obsAt 0, obsAt 0] <> [obsAt i | i <- [2 .. 1091]]

-- | 819 inputs (32,763 B Tier-3).
inputs819 :: [ByteString]
inputs819 = [inpAt i | i <- [0 .. 818]]

-- | 908 mint policies (32,691 B Tier-3).
mint908 :: [ByteString]
mint908 = [mintPolicy1 (polAt i) | i <- [0 .. 907]]

-- | 15,370 B 4-chunk Native script (@All@ of 480 @Sig@ leaves; payload offset 5, payload len 15,365).
bigNativePayload :: ByteString
bigNativePayload =
  "\x82\x01\x99"
    <> be 2 480
    <> mconcat ["\x82\x00\x58\x1c" <> BS.replicate 26 0x51 <> be 2 i | i <- [0 .. 479 :: Integer]]

bigNativeItem :: ByteString
bigNativeItem = "\x82\x00" <> cborBytesM bigNativePayload

-- | 16,342 B PlutusV3 script item (payload len 16,337; inside @scriptedOutputBytes@ = exact 16,384 B).
bigPlutusPayload :: ByteString
bigPlutusPayload = BS.replicate 16_337 0x42

bigPlutusItem :: ByteString
bigPlutusItem = "\x82\x03" <> cborBytesM bigPlutusPayload

bigPlutusOutput :: ByteString
bigPlutusOutput = scriptedOutputBytes bigPlutusItem

-- | 15,722 B canonical output with 1,200 distinct assets (40 policies × 30 assets, 10 B names).
out1200Assets :: ByteString
out1200Assets =
  "\xa2\x00\x58\x1d\x60"
    <> hash28 0x31
    <> "\x01\x82\x1a\x00\x1e\x84\x80\xb8\x28"
    <> mconcat
      [ "\x58\x1c"
        <> (BS.replicate 26 0x30 <> be 2 p)
        <> "\xb8\x1e"
        <> mconcat ["\x4a" <> BS.replicate 8 0x61 <> be 2 a <> "\x01" | a <- [0 .. 29 :: Integer]]
      | p <- [0 .. 39 :: Integer]
      ]

-- | 15,034 B 4-chunk single-policy mint item with 1,250 assets (10 B ascending names).
bigMintItem1250 :: ByteString
bigMintItem1250 =
  "\x82\x58\x1c"
    <> polAt 0
    <> "\xb9"
    <> be 2 1_250
    <> mconcat ["\x4a" <> BS.replicate 8 0x62 <> be 2 i <> "\x01" | i <- [0 .. 1_249 :: Integer]]

-- | Canonical @MidgardRedeemerWitness@ items (8 B normal, 16,009 B chunked, 15,511 B huge data).
redeemerItem :: Integer -> Integer -> ByteString
redeemerItem tag idx = "\x84" <> cborUintM tag <> cborUintM idx <> "\x41\x00\x82\x01\x02"

chunkedRedeemerItem :: Integer -> Integer -> ByteString
chunkedRedeemerItem tag idx = "\x84" <> cborUintM tag <> cborUintM idx <> "\x59" <> be 2 16_000 <> bs 16_000 0x42 <> "\x82\x01\x02"

hugeRedSpan :: ByteString
hugeRedSpan = "\x9f" <> BS.replicate 15_500 0x00 <> "\xff"

hugeRedItem :: ByteString
hugeRedItem = "\x84\x00\x00" <> encItem hugeRedSpan <> "\x82\x0a\x14"

forcedKeyD :: Data
forcedKeyD = Constr 0 [B (bytes 32 0x74), I 42]

forcedKeyB :: ByteString
forcedKeyB = serialise forcedKeyD

-- =============================================================================
-- 28. observer_order_invalid
-- =============================================================================

observerOrderInvalidRows :: TestTree
observerOrderInvalidRows =
  testGroup
    "28_observer_order_invalid"
    [ acceptedStep01Branch64Row
        fam
        "step_01 AcceptedSource (64-depth Branch MPF + mpf_chunked_verify)"
        "fraud_proofs/observer_order_invalid/step_01.main.spend"
        cat4
        280
        tfA
        (Constr 0 [Constr 0 [accA, I 1091]])
        (\s -> Constr 1 [Constr 0 [s, I 1091]])
    , forcedStep01Branch64Row
        fam
        "DirB"
        "step_01 ForcedSource (64-depth inline Branch MPF)"
        "fraud_proofs/observer_order_invalid/step_01.main.spend"
        cat4
        281
        tfB
        forcedKeyD
        (Just (Constr 16 [I 1092]))
        (\_ -> Constr 0 [Constr 0 [fSub1092, I 1092]])
        (\s -> Constr 1 [Constr 0 [s, I 1092]])
    , spendRow
        fam
        "DirA"
        "step_03 1,092 observers Tier-3 batch-24 hitting violation at index 1,091"
        "fraud_proofs/observer_order_invalid/step_03.main.spend"
        step3Ps
        (contTx name refsA inA1068 terminalHash (Constr 0 [accA, I 1091, boolD True]))
        (Constr 1 [Constr 0 [I 0, I 0, openA, B ckA1068, I 24]])
    , spendRow
        fam
        "DirB"
        "step_03 1,092 observers Tier-3 O(1) out-of-range (obsIdx=1,092)"
        "fraud_proofs/observer_order_invalid/step_03.main.spend"
        step3Ps
        (contTx name refsB inB1092 terminalHash (Constr 0 [fSub1092, I 1092, boolD False]))
        (Constr 1 [Constr 0 [I 0, I 0, openB, B ckB0, I 1]])
    , spendRow
        fam
        "DirB"
        "step_03 1,092 observers Tier-3 earlier violation at 1 before claimed 1,091"
        "fraud_proofs/observer_order_invalid/step_03.main.spend"
        step3Ps
        (contTx name refsB inB1091 terminalHash (Constr 0 [fSub1091, I 1091, boolD False]))
        (Constr 1 [Constr 0 [I 0, I 0, openB, B ckB0, I 24]])
    , finalizeRow
        fam
        "DirA"
        "step_04 finalize (+ thread burn + fraud_proof mint)"
        "fraud_proofs/observer_order_invalid/step_04.main.spend"
        finalizerParams
        name
        (Constr 0 [accA, I 1091, boolD True])
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
    ]
  where
    fam = "observer_order_invalid"
    cat4 = [0, 0, 0, 0x25]
    name = BS.pack cat4 <> hash28 0x28
    step3Ps = [B terminalHash, B (symbolBytes threadCs), B fpPolicy]
    tfA = mkTxFixture baseBody {bObservers = obs1092DirA}
    tfB = mkTxFixture baseBody {bObservers = obs1092DirB}
    accA = acceptedSubject tfA.tfTxId
    fSub1092 = forcedSubject tfB.tfTxId forcedKeyB (Just (Constr 16 [I 1092]))
    fSub1091 = forcedSubject tfB.tfTxId forcedKeyB (Just (Constr 16 [I 1091]))
    (refsA, carA) = tier3FieldRefs tfA 3
    (refsB, carB) = tier3FieldRefs tfB 3
    openA = bodyOpening tfA.tfCompactNormal carA
    openB = bodyOpening tfB.tfCompactForced carB
    ckA1068 = walkCpAt tfA.tfTxId 3 obs1092DirA 1068
    ckB0 = walkCpAt tfB.tfTxId 3 obs1092DirB 0
    inA1068 = Constr 0 [accA, I 1091, B (walkDigest ckA1068), I 1068, B (obsAt 1067), I 0]
    inB1092 = Constr 0 [fSub1092, I 1092, B (walkDigest ckB0), I 0, B "", I 0]
    inB1091 = Constr 0 [fSub1091, I 1091, B (walkDigest ckB0), I 0, B "", I 0]

-- =============================================================================
-- 29. observers_forbidden_on_untagged_network
-- =============================================================================

observersForbiddenRows :: TestTree
observersForbiddenRows =
  testGroup
    "29_observers_forbidden_on_untagged_network"
    [ finalizeRow
        fam
        "DirA"
        "step_02 Full arm 0 on 1,092 observers Tier-3 (+ thread/fraud mints)"
        "fraud_proofs/observers_forbidden_on_untagged_network/step_02.main.spend"
        step2Ps
        name
        (Constr 0 [acceptedSubject tfBad.tfTxId, I 255])
        refsBad
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p, bodyOpening tfBad.tfCompactNormal carBad]])
    , finalizeRow
        fam
        "DirB"
        "step_02 ShortCircuit arm 1 (tagged network 0, no field 3 + mints)"
        "fraud_proofs/observers_forbidden_on_untagged_network/step_02.main.spend"
        step2Ps
        name
        (Constr 0 [forcedSubject tfTagged.tfTxId forcedKeyB (Just (Constr 15 [])), I 0])
        []
        (\i o p -> Constr 1 [Constr 1 [I i, I o, I p, B tfTagged.tfCompactForced]])
    ]
  where
    fam = "observers_forbidden_on_untagged_network"
    name = BS.pack [0, 0, 0, 0x1d] <> hash28 0x29
    step2Ps = [B (symbolBytes roles.proofPolicy), toData roles.proofAddress, B (symbolBytes roles.threadPolicy), B fpPolicy]
    tfBad = mkTxFixture baseBody {bNetworkId = 255, bScriptIntegrityHash = nonEmptySih, bObservers = obs1092DirA}
    tfTagged = mkTxFixture baseBody {bNetworkId = 0, bScriptIntegrityHash = nonEmptySih, bObservers = obs1092DirA}
    (refsBad, carBad) = tier3FieldRefs tfBad 3

-- =============================================================================
-- 30. output_reference_script_decoding
-- =============================================================================

outputRefScriptDecodingRows :: TestTree
outputRefScriptDecodingRows =
  testGroup
    "30_output_reference_script_decoding"
    [ spendRow
        fam
        "DirA"
        "step_02 16,384 B output (16,337 B PlutusV3 ref script) Tier-3 + grammar cert"
        "fraud_proofs/output_reference_script_decoding/step_02.main.spend"
        step2Ps
        tx02Plutus
        (Constr 1 [Constr 0 [I 0, I 0, openPlutusN, boolD False, some (I (refAtIdx tx02Plutus grammarRef))]])
    , spendRow
        fam
        "DirB"
        "step_02 Dir B empty output short-circuits directly to step_06 resultNoFault"
        "fraud_proofs/output_reference_script_decoding/step_02.main.spend"
        step2Ps
        (contTx name [] inEmptyB terminalHash outEmptyB)
        (Constr 1 [Constr 0 [I 0, I 0, bodyOpening tfEmpty.tfCompactForced (inlineC (tfEmpty.tfFields !! 2)), boolD False, none]])
    , spendRow
        fam
        "DirA"
        "step_03 4,095 B chunk window on 16,384 B output stage-6 payload (4095->8190)"
        "fraud_proofs/output_reference_script_decoding/step_03.main.spend"
        step3Ps
        (contTx name [] st03In ownScript st03Out)
        (Constr 1 [Constr 0 [I 0, I 0, B (BS.take 4_095 (BS.drop 4_095 bigPlutusOutput))]])
    , spendRow
        fam
        "DirB"
        "step_03 Dir B non-canonical output routes to step_04 outputNonCanonical"
        "fraud_proofs/output_reference_script_decoding/step_03.main.spend"
        step3Ps
        (contTx name [] st03NcIn nextHash st03NcOut)
        (Constr 1 [Constr 0 [I 0, I 0, B badOutBytes]])
    , spendRow
        fam
        "DirA"
        "step_04 16,384 B output + grammar cert + 16,337 B PlutusV3 decode record + BoundedItem"
        "fraud_proofs/output_reference_script_decoding/step_04.main.spend"
        step4Ps
        tx04Plutus
        (Constr 1 [Constr 0 [I 0, I 0, openPlutusN, I (refAtIdx tx04Plutus decodeRecRef), some (I (refAtIdx tx04Plutus grammarRef))]])
    , spendRow
        fam
        "DirA"
        "step_05 15,370 B 480-Sig Native ref script 2-chunk 8,190 B window + 20 frames (budget 40)"
        "fraud_proofs/output_reference_script_decoding/step_05.main.spend"
        step5Ps
        (contTx name [] st05In ownScript st05Out)
        (Constr 1 [Constr 0 [I 0, I 0, B natCtrlBefore, some natProof0, some natProof1, List natFrames20, I 40]])
    , finalizeRow
        fam
        "DirB"
        "step_06 finalize Dir B resultNoFault contradicting accused malformed (+ mints)"
        "fraud_proofs/output_reference_script_decoding/step_06.main.spend"
        finalizerParams
        name
        (orsdScanStateData fSubMal 0 ORSD.resultMalformed 0 ORSD.absentOutputCommitment "" ownScript ORSD.resultNoFault)
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
    ]
  where
    fam = "output_reference_script_decoding"
    name = BS.pack [0x4f, 0x52, 0x53, 0x01] <> hash28 0x30
    step2Ps = [B scanHash, B terminalHash, B (symbolBytes threadCs), B fpPolicy, B grammarPolicy]
    step3Ps = [B nextHash, B (symbolBytes threadCs)]
    step4Ps = [B scanHash, B (symbolBytes threadCs), B fpPolicy, B decodePolicy, B grammarPolicy]
    step5Ps = [B terminalHash, B (symbolBytes threadCs)]

    tfPlutus = mkTxFixture baseBody {bOutputs = [bigPlutusOutput]}
    accPlutus = acceptedSubject tfPlutus.tfTxId
    (refsPlutus, carPlutus) = tier3FieldRefs tfPlutus 2
    gramPlutus = TxInInfo grammarRef (grammarCertOut tfPlutus.tfTxId 2 [bigPlutusOutput])
    openPlutusN = bodyOpening tfPlutus.tfCompactNormal carPlutus

    bndPlutus = orsdBoundData accPlutus 0 ORSD.resultPending
    tx02Plutus = contTx name (refsPlutus <> [gramPlutus]) bndPlutus scanHash (orsdOutputStateData bndPlutus bigPlutusOutput orsdInitialCtrlData ORSD.outputScanning)

    tfEmpty = mkTxFixture baseBody {bOutputs = [""]}
    fSubEmpty = forcedSubject tfEmpty.tfTxId forcedKeyB (Just (Constr 26 [I 0]))
    inEmptyB = orsdBoundData fSubEmpty 0 ORSD.resultMalformed
    outEmptyB = orsdScanStateData fSubEmpty 0 ORSD.resultMalformed 0 ORSD.absentOutputCommitment "" terminalHash ORSD.resultNoFault

    addr29 = "\x60" <> hash28 0x21
    -- Stage 6 payload chunk advance on 16,384 B output: cursor 4095 (rem 12289) -> 8190 (rem 8194)
    ctrl03In = orsdCtrlData 6 4_095 3 1 addr29 2_000_000 5 12_289 3 42 47 16_337
    ctrl03Out = orsdCtrlData 6 8_190 3 1 addr29 2_000_000 5 8_194 3 42 47 16_337
    st03In = orsdOutputStateData bndPlutus bigPlutusOutput ctrl03In ORSD.outputScanning
    st03Out = orsdOutputStateData bndPlutus bigPlutusOutput ctrl03Out ORSD.outputScanning

    badOutBytes = "\x80\x00"
    fSubMal = forcedSubject tfPlutus.tfTxId forcedKeyB (Just (Constr 26 [I 0]))
    bndMal = orsdBoundData fSubMal 0 ORSD.resultMalformed
    st03NcIn = orsdOutputStateData bndMal badOutBytes orsdInitialCtrlData ORSD.outputScanning
    st03NcOut = orsdOutputStateData bndMal badOutBytes orsdInitialCtrlData ORSD.outputNonCanonical

    ctrl04Done = orsdCtrlData 7 16_384 3 1 addr29 2_000_000 5 0 3 42 47 16_337
    st04In = orsdOutputStateData bndPlutus bigPlutusOutput ctrl04Done ORSD.outputCanonical
    plutusComm = boundedItemCommM 2 0 bigPlutusItem
    st04Out = orsdScanStateData accPlutus 0 ORSD.resultPending (toInteger (BS.length bigPlutusItem)) plutusComm "" scanHash (ORSD.resultPlutusRefusedBase + 7)
    recRefIn = decodeRecordRefIn 3 bigPlutusPayload (Just 7)
    tx04Plutus = contTx name (refsPlutus <> [gramPlutus, recRefIn]) st04In scanHash st04Out

    -- 15,370 B 480-Sig native ref script straddling chunk 0 / chunk 1 boundary (4074 -> 4714)
    natComm = boundedItemCommM 2 0 bigNativeItem
    natProof0 = boundedItemChunkProof4 2 0 bigNativeItem 0
    natProof1 = boundedItemChunkProof4 2 0 bigNativeItem 1
    natCtrlBefore = encodeStructCtrlM (StructCtrlM 0 5 4_074 15_370 (hashFrameM (FrameM "" 1 480 353 0 0)) 1 128)
    natCtrlAfter = encodeStructCtrlM (StructCtrlM 0 5 4_714 15_370 (hashFrameM (FrameM "" 1 480 333 0 0)) 1 148)
    natFrames20 = [frameDataM (FrameM "" 1 480 (353 - i) 0 0) | i <- [0 .. 19 :: Integer]]
    st05In = orsdScanStateData accPlutus 0 ORSD.resultPending 15_370 natComm natCtrlBefore ownScript ORSD.resultPending
    st05Out = orsdScanStateData accPlutus 0 ORSD.resultPending 15_370 natComm natCtrlAfter ownScript ORSD.resultPending

-- =============================================================================
-- 31. distinct_asset_accumulation_limit
-- =============================================================================

daalRows :: TestTree
daalRows =
  testGroup
    "31_distinct_asset_accumulation_limit"
    [ spendRow
        fam
        "DirA"
        "inputs 819 spend inputs Tier-3 batch-16 -> inputs_resolve"
        "fraud_proofs/distinct_asset_accumulation_limit/inputs.main.spend"
        [B resolveHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsInp819 daalInpIn resolveHash daalInpOut)
        (Constr 1 [Constr 0 [I 0, I 0, openInp819, B wcInp0, I 16]])
    , spendRow
        fam
        "DirA"
        "inputs_resolve 1 input with 64-depth Branch MPF -> inputs"
        "fraud_proofs/distinct_asset_accumulation_limit/inputs_resolve.main.spend"
        [B rankHash, B outGramHash, B (symbolBytes threadCs)]
        (contTx name [] pendResIn resumeInpHash pendResOut)
        (Constr 1 [Constr 0 [I 0, I 0, List [Constr 0 [B desc50, branch64InlineProof resNeighs]]]])
    , spendRow
        fam
        "DirA"
        "input_rank 819 reference inputs Tier-3 O(1) rank -> terminal"
        "fraud_proofs/distinct_asset_accumulation_limit/input_rank.main.spend"
        [B terminalHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsRef819 rankStateIn terminalHash (Constr 0 [bRef819, some (Constr 0 [I 819, I 42])]))
        (Constr 1 [Constr 0 [I 0, I 0, openRef819, I 819]])
    , spendRow
        fam
        "DirA"
        "outputs 1,200 assets in 15,722 B Tier-3 output (budget 64 pauses via OutputResumeV1)"
        "fraud_proofs/distinct_asset_accumulation_limit/outputs.main.spend"
        [B mintGramHash, B terminalHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsOut1200 out1200In ownScript out1200Paused)
        (Constr 1 [Constr 0 [I 0, I 0, openOut1200, B wcOut0, I 64]])
    , spendRow
        fam
        "DirB"
        "outputs Dir B malformed output -> terminal crossing=None"
        "fraud_proofs/distinct_asset_accumulation_limit/outputs.main.spend"
        [B mintGramHash, B terminalHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name [] outMalfIn terminalHash (Constr 0 [bMalfOut, none]))
        (Constr 1 [Constr 0 [I 0, I 0, bodyOpening tfMalfOut.tfCompactForced (inlineC (tfMalfOut.tfFields !! 2)), B wcMalfOut0, I 5]])
    , spendRow
        fam
        "DirA"
        "mint 908 policies Tier-3 batch-64 -> self-loop"
        "fraud_proofs/distinct_asset_accumulation_limit/mint.main.spend"
        [B terminalHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsMint908 mint908In ownScript mint908Out)
        (Constr 1 [Constr 0 [I 0, I 0, openMint908, B wcMint0, I 64]])
    , spendRow
        fam
        "DirB"
        "mint Dir B malformed mint -> terminal crossing=None"
        "fraud_proofs/distinct_asset_accumulation_limit/mint.main.spend"
        [B terminalHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name [] mintMalfIn terminalHash (Constr 0 [bMalfMint, none]))
        (Constr 1 [Constr 0 [I 0, I 0, bodyOpening tfMalfMint.tfCompactForced (inlineC (tfMalfMint.tfFields !! 5)), B wcMalfMint0, I 3]])
    , finalizeRow
        fam
        "DirA"
        "terminal finalize Dir A OutputAssetLimit crossing (+ mints)"
        "fraud_proofs/distinct_asset_accumulation_limit/terminal.main.spend"
        finalizerParams
        name
        (Constr 0 [bOut1200, some (Constr 1 [I 0, I 84])])
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
    , finalizeRow
        fam
        "DirB"
        "terminal finalize Dir B no crossing convicting MintAssetLimit (+ mints)"
        "fraud_proofs/distinct_asset_accumulation_limit/terminal.main.spend"
        finalizerParams
        name
        (Constr 0 [bMalfMint, none])
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
    ]
  where
    fam = "distinct_asset_accumulation_limit"
    name = BS.pack [0, 0, 0, 0x2c] <> hash28 0x31
    resolveHash = hash28 0x72
    rankHash = hash28 0x73
    outGramHash = hash28 0x74
    mintGramHash = hash28 0x76
    resumeInpHash = hash28 0x71

    mkBound subj compact preR = Constr 0 [subj, B compact, Constr 0 [boolD False], B preR]
    curD b fi ph dg = Constr 0 [b, I fi, Constr ph [], B dg]
    wStD c comp cnt resOpt mIdx = Constr 0 [c, boolD comp, I cnt, resOpt, I mIdx]

    -- 819 spend inputs
    tfInp819 = mkTxFixture baseBody {bInputs = inputs819}
    bInp819 = mkBound (acceptedSubject tfInp819.tfTxId) tfInp819.tfCompactNormal emptyRoot
    (refsInp819, carInp819) = tier3FieldRefs tfInp819 0
    openInp819 = bodyOpening tfInp819.tfCompactNormal carInp819
    wcInp0 = walkCpAt tfInp819.tfTxId 0 inputs819 0
    wcInp16 = walkCpAt tfInp819.tfTxId 0 inputs819 16
    daalInpIn = wStD (curD bInp819 0 1 (walkDigest wcInp0)) False 0 none 0
    daalInpNext = wStD (curD bInp819 0 1 (walkDigest wcInp16)) False 0 none 0
    daalInpOut = Constr 0 [B ownScript, daalInpNext, I 0, List (B <$> take 16 inputs819)]

    -- inputs_resolve with 64-depth Branch MPF
    resItem = inpAt 0
    z32 = bytes 32 0x00
    summary = "\x83" <> h32 z32 <> "\x01\x01"
    desc50 =
      "\x90\x01\x00\x18\x2a"
        <> h32 z32
        <> cborBytes ("\x60" <> bytes 28 0x31)
        <> cborUintM 2_000_000
        <> cborUintM 50
        <> h32 z32
        <> cborUintM 5
        <> "\x20\x40\x00\x40"
        <> summary
        <> summary
        <> summary
    resNeighs = mkBranch64Neighbors 310
    resPreRoot = mkBranch64Root resItem desc50 resNeighs
    bRes = mkBound (acceptedSubject tfInp819.tfTxId) tfInp819.tfCompactNormal resPreRoot
    wcInp1 = walkCpAt tfInp819.tfTxId 0 inputs819 1
    pendResIn = Constr 0 [B resumeInpHash, wStD (curD bRes 0 1 (walkDigest wcInp1)) False 0 none 0, I 0, List [B resItem]]
    pendResOut = wStD (curD bRes 0 1 (walkDigest wcInp1)) False 50 none 0

    -- input_rank on 819 ref inputs
    tfRef819 = mkTxFixture baseBody {bRefInputs = inputs819}
    bRef819 = mkBound (acceptedSubject tfRef819.tfTxId) tfRef819.tfCompactNormal emptyRoot
    (refsRef819, carRef819) = tier3FieldRefs tfRef819 1
    openRef819 = bodyOpening tfRef819.tfCompactNormal carRef819
    highInput = inputItem (bytes 32 0xff) 0
    rankStateIn = Constr 0 [bRef819, I 0, B highInput, I 42]

    -- 1,200 assets output (15,722 B Tier-3)
    tfOut1200 = mkTxFixture baseBody {bOutputs = [out1200Assets]}
    bOut1200 = mkBound (acceptedSubject tfOut1200.tfTxId) tfOut1200.tfCompactNormal emptyRoot
    (refsOut1200, carOut1200) = tier3FieldRefs tfOut1200 2
    openOut1200 = bodyOpening tfOut1200.tfCompactNormal carOut1200
    wcOut0 = walkCpAt tfOut1200.tfTxId 2 [out1200Assets] 0
    out1200In = wStD (curD bOut1200 2 1 (walkDigest wcOut0)) False 0 none 0
    out1200Paused = wStD (curD bOut1200 2 1 (walkDigest wcOut0)) False 90 (some (Constr 0 [I 858, I 37, I 30, I 90])) 0

    -- Malformed output Dir B
    tfMalfOut = mkTxFixture baseBody {bOutputs = ["\xa2\x00\x40\x01\x00"]}
    bMalfOut = mkBound (forcedSubject tfMalfOut.tfTxId forcedKeyB (Just (Constr 43 [I 0, I 0]))) tfMalfOut.tfCompactForced emptyRoot
    wcMalfOut0 = walkCpAt tfMalfOut.tfTxId 2 ["\xa2\x00\x40\x01\x00"] 0
    outMalfIn = wStD (curD bMalfOut 2 1 (walkDigest wcMalfOut0)) False 0 none 0

    -- 908 mint policies Tier-3
    tfMint908 = mkTxFixture baseBody {bMint = mint908}
    bMint908 = mkBound (acceptedSubject tfMint908.tfTxId) tfMint908.tfCompactNormal emptyRoot
    (refsMint908, carMint908) = tier3FieldRefs tfMint908 5
    openMint908 = bodyOpening tfMint908.tfCompactNormal carMint908
    wcMint0 = walkCpAt tfMint908.tfTxId 5 mint908 0
    wcMint64 = walkCpAt tfMint908.tfTxId 5 mint908 64
    mint908In = wStD (curD bMint908 5 1 (walkDigest wcMint0)) False 0 none 0
    mint908Out = wStD (curD bMint908 5 1 (walkDigest wcMint64)) False 64 none 64

    -- Malformed mint Dir B
    tfMalfMint = mkTxFixture baseBody {bMint = ["\x00"]}
    bMalfMint = mkBound (forcedSubject tfMalfMint.tfTxId forcedKeyB (Just (Constr 44 [I 0]))) tfMalfMint.tfCompactForced emptyRoot
    wcMalfMint0 = walkCpAt tfMalfMint.tfTxId 5 ["\x00"] 0
    mintMalfIn = wStD (curD bMalfMint 5 1 (walkDigest wcMalfMint0)) False 0 none 0

-- =============================================================================
-- 32. mint_declared_asset_limit
-- =============================================================================

mintDeclaredAssetLimitRows :: TestTree
mintDeclaredAssetLimitRows =
  testGroup
    "32_mint_declared_asset_limit"
    [ spendRow
        fam
        "DirA"
        "step_02 ResumeGrammar batch-24 on 908-policy Tier-3 mint field"
        "fraud_proofs/mint_declared_asset_limit/step_02.main.spend"
        step2Ps
        (contTx name refs908 (authGramD acc908 900 (grammarDigest gc908_0) Nothing) ownScript (authGramD acc908 900 (grammarDigest gc908_24) Nothing))
        (Constr 1 [Constr 2 [I 0, I 0, open908, B gc908_0, I 24]])
    , spendRow
        fam
        "DirA"
        "step_02 FinishGrammar O(1) on 908-policy Tier-3 (index 900)"
        "fraud_proofs/mint_declared_asset_limit/step_02.main.spend"
        step2Ps
        (contTx name refs908 (authGramD acc908 900 (grammarDigest gc908_End) (Just ext900)) scanHash initFold900)
        (Constr 1 [Constr 3 [I 0, I 0, open908, B gc908_End]])
    , spendRow
        fam
        "DirA"
        "step_02 FinishGrammar O(1) on 16,382-item Tier-3 (index 16,381)"
        "fraud_proofs/mint_declared_asset_limit/step_02.main.spend"
        step2Ps
        (contTx name refs16382 (authGramD acc16382 16_381 (grammarDigest gc16382_End) (Just ext16381)) scanHash initFold16381)
        (Constr 1 [Constr 3 [I 0, I 0, open16382, B gc16382_End]])
    , spendRow
        fam
        "DirA"
        "step_03 max stagedFoldBudget=192 across 908-policy Tier-3 (21 policies)"
        "fraud_proofs/mint_declared_asset_limit/step_03.main.spend"
        step3Ps
        (contTx name refs908 initFold900 ownScript fold900After21)
        (Constr 1 [Constr 0 [I 0, I 0, open908, B wc908_0, I 192]])
    , spendRow
        fam
        "DirB"
        "step_03 Dir B earlier crossing at policy 0 on 908-policy Tier-3 -> step_04 False"
        "fraud_proofs/mint_declared_asset_limit/step_03.main.spend"
        step3Ps
        (contTx name refsEarly initEarlyB terminalHash (Constr 0 [fSubEarly, I 900, boolD False]))
        (Constr 1 [Constr 0 [I 0, I 0, openEarlyB, B wcEarly0, I 192]])
    , finalizeRow
        fam
        "DirB"
        "step_04 finalize Dir B False (+ mints)"
        "fraud_proofs/mint_declared_asset_limit/step_04.main.spend"
        finalizerParams
        name
        (Constr 0 [fSubEarly, I 900, boolD False])
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
    ]
  where
    fam = "mint_declared_asset_limit"
    name = BS.pack [0, 0, 0, 0x2c] <> hash28 0x32
    step2Ps = [B scanHash, B terminalHash, B (symbolBytes threadCs), B fpPolicy]
    step3Ps = [B terminalHash, B (symbolBytes threadCs), B fpPolicy]
    authGramD subj idx h mExt =
      Constr 1 [Constr 0 [subj, I idx], B h, maybe none (\(o, l) -> some (Constr 0 [I o, I l])) mExt]
    foldD subj idx tPol tDecl ckH acc prevPol =
      Constr 0 [subj, I idx, B tPol, I tDecl, B ckH, I acc, B prevPol, B "", I 0, I 0, I 0, B "", I MDAL.outcomeScanning]

    tf908 = mkTxFixture baseBody {bMint = mint908}
    acc908 = acceptedSubject tf908.tfTxId
    (refs908, car908) = tier3FieldRefs tf908 5
    open908 = bodyOpening tf908.tfCompactNormal car908
    gc908_0 = grammarCpAt tf908.tfTxId 5 mint908 0
    gc908_24 = grammarCpAt tf908.tfTxId 5 mint908 24
    gc908_End = grammarCpAt tf908.tfTxId 5 mint908 908
    ext900 = itemPayloadExtent mint908 900
    wc908_0 = walkCpAt tf908.tfTxId 5 mint908 0
    wc908_21 = walkCpAt tf908.tfTxId 5 mint908 21
    initFold900 = foldD acc908 900 (polAt 900) 1 (walkDigest wc908_0) 0 ""
    fold900After21 = foldD acc908 900 (polAt 900) 1 (walkDigest wc908_21) 21 (polAt 20)

    items16382 = replicate 16_381 "" <> [mintDeclared (hash28 0x22) 16_384]
    tf16382 = mkTxFixture baseBody {bMint = items16382}
    acc16382 = acceptedSubject tf16382.tfTxId
    (refs16382, car16382) = tier3FieldRefs tf16382 5
    open16382 = bodyOpening tf16382.tfCompactNormal car16382
    gc16382_End = grammarCpAt tf16382.tfTxId 5 items16382 16_382
    ext16381 = itemPayloadExtent items16382 16_381
    wc16382_0 = walkCpAt tf16382.tfTxId 5 items16382 0
    initFold16381 = foldD acc16382 16_381 (hash28 0x22) 16_384 (walkDigest wc16382_0) 0 ""

    itemsEarly = mintDeclared (polAt 0) 16_385 : [mintPolicy1 (polAt i) | i <- [1 .. 907]]
    tfEarly = mkTxFixture baseBody {bMint = itemsEarly}
    fSubEarly = forcedSubject tfEarly.tfTxId forcedKeyB (Just (Constr MDAL.mintDeclaredAssetLimitReasonTag [I 900]))
    (refsEarly, carEarly) = tier3FieldRefs tfEarly 5
    openEarlyB = bodyOpening tfEarly.tfCompactForced carEarly
    wcEarly0 = walkCpAt tfEarly.tfTxId 5 itemsEarly 0
    initEarlyB = foldD fSubEarly 900 (polAt 900) 1 (walkDigest wcEarly0) 0 ""

-- =============================================================================
-- 33. mint_item_non_canonical
-- =============================================================================

mintItemNonCanonicalRows :: TestTree
mintItemNonCanonicalRows =
  testGroup
    "33_mint_item_non_canonical"
    [ spendRow
        fam
        "DirA"
        "step_02 908-policy 32 KB Tier-3 batch-32 self-loop"
        "fraud_proofs/mint_item_non_canonical/step_02.main.spend"
        step2Ps
        (contTx name refs908 (Constr 0 [acc908, I 907, none]) ownScript (Constr 0 [acc908, I 907, some (Constr 0 [I 32, I 1_155, I 0, I 0, B ""])]))
        (Constr 1 [Constr 0 [I 0, I 0, open908]])
    , spendRow
        fam
        "DirA"
        "step_02 908-policy 32 KB Tier-3 final batch (896..907) -> step_03"
        "fraud_proofs/mint_item_non_canonical/step_02.main.spend"
        step2Ps
        (contTx name refs908 (Constr 0 [acc908, I 907, some (Constr 0 [I 896, I 32_259, I 0, I 0, B ""])]) scanHash out907Scan)
        (Constr 1 [Constr 0 [I 0, I 0, open908]])
    , spendRow
        fam
        "DirA"
        "step_03 15,034 B 1,250-asset mint item 8,190 B 2-chunk window batch-32"
        "fraud_proofs/mint_item_non_canonical/step_03.main.spend"
        step3Ps
        (contTx name [] stBigIn ownScript stBigOut)
        (Constr 1 [Constr 0 [I 0, I 0, B (BS.take 8_190 bigMintItem1250)]])
    , finalizeRow
        fam
        "DirB"
        "step_04 Dir B Phase-8 compound fault convicting Phase-12 ValueNotPreserved (+ mints)"
        "fraud_proofs/mint_item_non_canonical/step_04.main.spend"
        finalizerParams
        name
        stDirBCompound
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
    ]
  where
    fam = "mint_item_non_canonical"
    name = BS.pack [0, 0, 0, 0x2a] <> hash28 0x33
    step2Ps = [B scanHash, B (symbolBytes threadCs), B fpPolicy]
    step3Ps = [B terminalHash, B (symbolBytes threadCs)]

    badPol907 = "\x82\x58\x1c" <> polAt 907 <> "\xa1\x40\x00"
    items908NC = [mintPolicy1 (polAt i) | i <- [0 .. 906]] <> [badPol907]
    tf908 = mkTxFixture baseBody {bMint = items908NC}
    acc908 = acceptedSubject tf908.tfTxId
    (refs908, car908) = tier3FieldRefs tf908 5
    open908 = bodyOpening tf908.tfCompactNormal car908
    chunkHashes4095 raw =
      let go s
            | BS.null s = []
            | otherwise = let (h, t) = BS.splitAt 4_095 s in blake h : go t
       in List (B <$> go raw)
    ctrlD stg cur remC prevP prevAO = Constr 0 [I stg, I cur, I remC, B prevP, prevAO]
    scanStD subj idx raw c outc =
      Constr 0 [subj, I idx, I (toInteger (BS.length raw)), B (blake raw), chunkHashes4095 raw, c, I outc]

    out907Scan = scanStD acc908 907 badPol907 (ctrlD 0 0 0 (polAt 906) none) 0
    -- 15,034 B 1,250-asset item: stage 1, cursor 34 -> 34 + 32*12 = 418, rem 1250 -> 1218
    stBigIn = scanStD acc908 0 bigMintItem1250 (ctrlD 1 34 1_250 "" none) 0
    lastAsset31 = BS.replicate 8 0x62 <> be 2 31
    stBigOut = scanStD acc908 0 bigMintItem1250 (ctrlD 1 418 1_218 "" (some (B lastAsset31))) 0
    fSubVnp = forcedSubject tf908.tfTxId forcedKeyB (Just (Constr 46 []))
    stDirBCompound = scanStD fSubVnp 907 badPol907 (ctrlD 1 32 1 (polAt 906) none) MINC.outcomeNonCanonical

-- =============================================================================
-- 34. script_integrity_hash_missing
-- =============================================================================

scriptIntegrityHashMissingRows :: TestTree
scriptIntegrityHashMissingRows =
  testGroup
    "34_script_integrity_hash_missing"
    [ spendRow
        fam
        "DirA"
        "step_03 StartStaged arm 1 (budget 32 on 30.4 KB Tier-3 script_witnesses)"
        "fraud_proofs/script_integrity_hash_missing/step_03.main.spend"
        [B terminalHash, B scriptGramHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsS6 (Constr 0 [accSih, B tfSih.tfWitnessSetHash]) scriptGramHash stGram32)
        (Constr 1 [Constr 1 [I 0, I 0, openS6, I 32]])
    , spendRow
        fam
        "DirA"
        "script_scan batch-32 completing on 30.4 KB Tier-3 script_witnesses"
        "fraud_proofs/script_integrity_hash_missing/script_scan.main.spend"
        [B redGramHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsS6 stScan769 redGramHash stScanDone)
        (Constr 1 [Constr 0 [I 0, I 0, openS6, B wcS6_769, I 32]])
    , spendRow
        fam
        "DirA"
        "redeemer_grammar Resume batch-32 on 18 KB Tier-3 redeemers (2,000 items)"
        "fraud_proofs/script_integrity_hash_missing/redeemer_grammar.main.spend"
        [B terminalHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsR8 stRedGram0 ownScript stRedGram32)
        (Constr 1 [Constr 1 [I 0, I 0, openR8, B gcR8_0, I 32]])
    , spendRow
        fam
        "DirB"
        "step_03 DirectNonEmptyHash arm 2 (1-tx Dir B short-circuit, zero field openings)"
        "fraud_proofs/script_integrity_hash_missing/step_03.main.spend"
        [B terminalHash, B scriptGramHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name [] (Constr 0 [fSubNonEmpty, B tfNonEmpty.tfWitnessSetHash]) terminalHash decNonEmpty)
        (Constr 1 [Constr 2 [I 0, I 0, B tfNonEmpty.tfCompactForced]])
    , finalizeRow
        fam
        "DirB"
        "step_04 finalize Dir B non-empty SIH (+ mints)"
        "fraud_proofs/script_integrity_hash_missing/step_04.main.spend"
        finalizerParams
        name
        decNonEmpty
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
    ]
  where
    fam = "script_integrity_hash_missing"
    name = BS.pack [0, 0, 0, 0x0e] <> hash28 0x34
    scriptGramHash = hash28 0x71
    redGramHash = hash28 0x73

    wits801 = replicate 800 sigNativeItem <> [plutusV3Item]
    reds2000 = replicate 2_000 (redeemerItem 0 0)
    tfSih = mkTxFixture baseBody {bScriptWits = wits801, bRedeemers = reds2000, bScriptIntegrityHash = emptySih}
    tfNonEmpty = mkTxFixture baseBody {bScriptWits = wits801, bRedeemers = reds2000, bScriptIntegrityHash = nonEmptySih}
    accSih = acceptedSubject tfSih.tfTxId
    fSubNonEmpty = forcedSubject tfNonEmpty.tfTxId forcedKeyB (Just (Constr SIHMiss.scriptIntegrityHashMissingReasonTag []))

    (refsS6, carS6) = tier3FieldRefs tfSih 6
    (refsR8, carR8) = tier3FieldRefs tfSih 8
    openS6 = witnessOpening tfSih.tfCompactNormal tfSih.tfWitnessSetData carS6
    openR8 = witnessOpening tfSih.tfCompactNormal tfSih.tfWitnessSetData carR8

    gcS6_32 = grammarCpAt tfSih.tfTxId 6 wits801 32
    stGram32 = Constr 0 [accSih, B tfSih.tfWitnessSetHash, B emptySih, Constr 0 [B (grammarDigest gcS6_32)]]
    wcS6_769 = walkCpAt tfSih.tfTxId 6 wits801 769
    stScan769 = Constr 0 [accSih, B tfSih.tfWitnessSetHash, B emptySih, Constr 1 [B (walkDigest wcS6_769), boolD False]]
    stScanDone = Constr 0 [accSih, B tfSih.tfWitnessSetHash, B emptySih, Constr 2 [boolD True]]
    gcR8_0 = grammarCpAt tfSih.tfTxId 8 reds2000 0
    gcR8_32 = grammarCpAt tfSih.tfTxId 8 reds2000 32
    stRedGram0 = Constr 0 [accSih, B tfSih.tfWitnessSetHash, B emptySih, Constr 3 [B (grammarDigest gcR8_0), boolD True]]
    stRedGram32 = Constr 0 [accSih, B tfSih.tfWitnessSetHash, B emptySih, Constr 3 [B (grammarDigest gcR8_32), boolD True]]
    decNonEmpty = Constr 0 [fSubNonEmpty, B nonEmptySih, boolD False, boolD False]

-- =============================================================================
-- 35. script_integrity_hash_mismatch
-- =============================================================================

scriptIntegrityHashMismatchRows :: TestTree
scriptIntegrityHashMismatchRows =
  testGroup
    "35_script_integrity_hash_mismatch"
    [ acceptedStep01Branch64Row
        fam
        "step_01 AcceptedSource (64-depth Branch MPF + mpf_chunked_verify)"
        "fraud_proofs/script_integrity_hash_mismatch/step_01.main.spend"
        cat4
        350
        tfBig
        (Constr 0 [accBig, hdr350, B tfBig.tfCompactNormal])
        (\s -> Constr 1 [Constr 0 [s]])
    , spendRow
        fam
        "DirA"
        "family_entry opens 819 spend inputs Tier-3 -> all_purposes_spend"
        "fraud_proofs/script_integrity_hash_mismatch/family_entry.main.spend"
        [B scanHash, B nextHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsInp819 biBig scanHash apSpendInit)
        (Constr 1 [Constr 0 [I 0, I 0, openInp819]])
    , spendRow
        fam
        "DirA"
        "all_purposes_spend_resolve 1 input with 64-depth Branch MPF"
        "fraud_proofs/direct_script_derivation/all_purposes_spend_resolve.main.spend"
        [B nextHash, B (symbolBytes threadCs)]
        (contTx name [] pendSpendIn resumeHash apSpendAfter1)
        (Constr 1 [Constr 0 [I 0, I 0, List [Constr 0 [B descV3, branch64InlineProof spendNeighs, some (Constr 0 [srcV3, List []])]]]])
    , spendRow
        fam
        "DirA"
        "all_purposes_mint 908 policies Tier-3 batch-16"
        "fraud_proofs/direct_script_derivation/all_purposes_mint.main.spend"
        [B nextHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsMint908V3 apMintIn ownScript apMintOut)
        (Constr 1 [Constr 0 [I 0, I 0, openMint908V3, B wcMintV3_0, List (replicate 16 (Constr 0 [srcV3, List []]))]])
    , finalizeRow
        fam
        "DirA"
        "terminal Dir A mismatched SIH with bitmap 3 (+ mints)"
        "fraud_proofs/script_integrity_hash_mismatch/terminal.main.spend"
        finalizerParams
        name
        (apStateD (curD bArb 2 1 rootA) idxV3 (factsD 3 none False) True)
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p, B tfArb.tfWitnessSetCbor]])
    , finalizeRow
        fam
        "DirB"
        "terminal Dir B refuting false ScriptIntegrityHashMismatch on honest SIH(3) (+ mints)"
        "fraud_proofs/script_integrity_hash_mismatch/terminal.main.spend"
        finalizerParams
        name
        (apStateD (curD bHon3 2 1 rootA) idxV3 (factsD 3 none False) True)
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p, B tfHon3.tfWitnessSetCbor]])
    ]
  where
    fam = "script_integrity_hash_mismatch"
    cat4 = [0, 0, 0, 0x39]
    name = BS.pack cat4 <> hash28 0x35
    rootA = bytes 32 0x44
    resumeHash = hash28 0x69
    hashV3 = bytes 28 0x22

    srcV3 = Constr 0 [I 6, I 0, B "\x00", I 3, B hashV3, I 10, B (bytes 32 0xa1)]
    idxV3 = Constr 0 [B (singleLeafRoot hashV3 (serialise srcV3)), I 1]
    boundV1D subj compact preR = Constr 0 [subj, B compact, Constr 0 [boolD False], B preR]
    curD b fi ph dg = Constr 0 [b, I fi, Constr ph [], B dg]
    factsD bm pr rch = Constr 0 [I bm, pr, boolD rch]
    apStateD c idx f comp = Constr 0 [c, idx, f, boolD comp]

    -- 819 inputs + 32 KB redeemers/scripts tx
    tfBig = mkTxFixture baseBody {bInputs = inputs819, bScriptIntegrityHash = nonEmptySih}
    accBig = acceptedSubject tfBig.tfTxId
    neigh350 = mkBranch64Neighbors 350
    hdr350 = headerDataFor (mkBranch64Root tfBig.tfTxId tfBig.tfNormalSource neigh350) 1 emptyRoot 0 1_500 44 155_381
    bBig = boundV1D accBig tfBig.tfCompactNormal rootA
    biBig = Constr 0 [bBig, idxV3]
    (refsInp819, carInp819) = tier3FieldRefs tfBig 0
    openInp819 = bodyOpening tfBig.tfCompactNormal carInp819
    wcInp0 = walkCpAt tfBig.tfTxId 0 inputs819 0
    apSpendInit = apStateD (curD bBig 0 1 (walkDigest wcInp0)) idxV3 (factsD 0 none False) False

    -- spend_resolve with 64-depth Branch MPF
    inp0 = inpAt 0
    summary = "\x83" <> h32 rootA <> "\x01\x01"
    descV3 =
      "\x90\x01\x00\x18\x32"
        <> h32 rootA
        <> cborBytes ("\x70" <> hashV3)
        <> cborUintM 5_000_000
        <> cborUintM 0
        <> h32 rootA
        <> cborUintM 5
        <> "\x20\x40\x00\x40"
        <> summary
        <> summary
        <> summary
    spendNeighs = mkBranch64Neighbors 351
    spendPreRoot = mkBranch64Root inp0 descV3 spendNeighs
    bSpend = boundV1D accBig tfBig.tfCompactNormal spendPreRoot
    wcInp1 = walkCpAt tfBig.tfTxId 0 inputs819 1
    apSpendIn = apStateD (curD bSpend 0 1 (walkDigest wcInp1)) idxV3 (factsD 0 none False) False
    pendSpendIn = Constr 0 [B resumeHash, apSpendIn, List [B inp0]]
    apSpendAfter1 = apStateD (curD bSpend 0 1 (walkDigest wcInp1)) idxV3 (factsD 1 none False) False

    -- 908 mint policies (all hashV3, 32,691 B Tier-3)
    mint908V3 = replicate 908 (mintPolicy1 hashV3)
    tfMint908V3 = mkTxFixture baseBody {bMint = mint908V3}
    bMintV3 = boundV1D (acceptedSubject tfMint908V3.tfTxId) tfMint908V3.tfCompactNormal rootA
    (refsMint908V3, carMint908V3) = tier3FieldRefs tfMint908V3 5
    openMint908V3 = bodyOpening tfMint908V3.tfCompactNormal carMint908V3
    wcMintV3_0 = walkCpAt tfMint908V3.tfTxId 5 mint908V3 0
    wcMintV3_16 = walkCpAt tfMint908V3.tfTxId 5 mint908V3 16
    apMintIn = apStateD (curD bMintV3 5 1 (walkDigest wcMintV3_0)) idxV3 (factsD 0 none False) False
    apMintOut = apStateD (curD bMintV3 5 1 (walkDigest wcMintV3_16)) idxV3 (factsD 1 none False) False

    -- Terminal Dir A & Dir B with 32 KB redeemers commitment
    bigReds = [hugeRedItem, hugeRedItem]
    redHash32k = blake (fieldOf bigReds)
    honestSih3 = blake ("\x82\x58\x20" <> redHash32k <> "\xa2\x02" <> canonicalCostModelView <> "\x18\x80" <> canonicalCostModelView)
    tfArb = mkTxFixture baseBody {bRedeemers = bigReds, bScriptIntegrityHash = nonEmptySih}
    tfHon3 = mkTxFixture baseBody {bRedeemers = bigReds, bScriptIntegrityHash = honestSih3}
    bArb = boundV1D (acceptedSubject tfArb.tfTxId) tfArb.tfCompactNormal rootA
    bHon3 = boundV1D (forcedSubject tfHon3.tfTxId forcedKeyB (Just (Constr SIHMis.scriptIntegrityHashMismatchReasonTag []))) tfHon3.tfCompactForced rootA

-- =============================================================================
-- 36. witness_script_decoding
-- =============================================================================

witnessScriptDecodingRows :: TestTree
witnessScriptDecodingRows =
  testGroup
    "36_witness_script_decoding"
    [ spendRow
        fam
        "DirA"
        "step_02 31.7 KB Tier-3 script_witnesses + grammar cert + 16,342 B PlutusV3 decode record"
        "fraud_proofs/witness_script_decoding/step_02.main.spend"
        step2Ps
        tx02Plutus
        (Constr 1 [Constr 0 [I 0, I 0, openWitsN, I (refAtIdx tx02Plutus decodeRecRef), boolD False, some (I (refAtIdx tx02Plutus grammarRef))]])
    , spendRow
        fam
        "DirA"
        "step_02 31.7 KB Tier-3 script_witnesses + grammar cert + 15,370 B Native BoundedItem commit"
        "fraud_proofs/witness_script_decoding/step_02.main.spend"
        step2Ps
        tx02Native
        (Constr 1 [Constr 0 [I 0, I 0, openWitsN, I (-1), boolD False, some (I (refAtIdx tx02Native grammarRef))]])
    , spendRow
        fam
        "DirA"
        "step_03 15,370 B 480-Sig Native witness script 2-chunk 8,190 B window + 20 frames (budget 40)"
        "fraud_proofs/witness_script_decoding/step_03.main.spend"
        step3Ps
        (contTx name [] st03In ownScript st03Out)
        (Constr 1 [Constr 0 [I 0, I 0, B natCtrlBefore, some natProof0, some natProof1, List natFrames20, I 40]])
    , finalizeRow
        fam
        "DirB"
        "step_04 Dir B Phase-5 compound fault convicting Phase-12 ValueNotPreserved (+ mints)"
        "fraud_proofs/witness_script_decoding/step_04.main.spend"
        [B (symbolBytes threadCs), B (symbolBytes roles.proofPolicy), toData roles.proofAddress]
        name
        (wsStateData fSubVnp tfWits.tfWitnessSetHash 0 WSD.resultPending 15_370 natComm "" ownScript WSD.resultHeaderMalformed)
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
    ]
  where
    fam = "witness_script_decoding"
    name = BS.pack [0x57, 0x53, 0x44, 0x01] <> hash28 0x36
    step2Ps = [B scanHash, B (symbolBytes threadCs), B fpPolicy, B decodePolicy, B grammarPolicy]
    step3Ps = [B terminalHash, B (symbolBytes threadCs)]

    wits32k = [bigNativeItem, bigPlutusItem]
    tfWits = mkTxFixture baseBody {bScriptWits = wits32k}
    accWits = acceptedSubject tfWits.tfTxId
    (refsWits, carWits) = tier3FieldRefs tfWits 6
    gramWits = TxInInfo grammarRef (grammarCertOut tfWits.tfTxId 6 wits32k)
    openWitsN = witnessOpening tfWits.tfCompactNormal tfWits.tfWitnessSetData carWits

    plutComm = boundedItemCommM 6 1 bigPlutusItem
    recRefIn = decodeRecordRefIn 3 bigPlutusPayload (Just 5)
    tx02Plutus =
      contTx
        name
        (refsWits <> [gramWits, recRefIn])
        (wsBoundData accWits tfWits.tfWitnessSetHash 1 WSD.resultPending)
        scanHash
        (wsStateData accWits tfWits.tfWitnessSetHash 1 WSD.resultPending 16_342 plutComm "" scanHash (WSD.resultPlutusRefusedBase + 5))

    natComm = boundedItemCommM 6 0 bigNativeItem
    natInitCbor = encodeStructCtrlM (StructCtrlM 0 5 5 15_370 "" 0 0)
    tx02Native =
      contTx
        name
        (refsWits <> [gramWits])
        (wsBoundData accWits tfWits.tfWitnessSetHash 0 WSD.resultPending)
        scanHash
        (wsStateData accWits tfWits.tfWitnessSetHash 0 WSD.resultPending 15_370 natComm natInitCbor scanHash WSD.resultPending)

    natProof0 = boundedItemChunkProof4 6 0 bigNativeItem 0
    natProof1 = boundedItemChunkProof4 6 0 bigNativeItem 1
    natCtrlBefore = encodeStructCtrlM (StructCtrlM 0 5 4_074 15_370 (hashFrameM (FrameM "" 1 480 353 0 0)) 1 128)
    natCtrlAfter = encodeStructCtrlM (StructCtrlM 0 5 4_714 15_370 (hashFrameM (FrameM "" 1 480 333 0 0)) 1 148)
    natFrames20 = [frameDataM (FrameM "" 1 480 (353 - i) 0 0) | i <- [0 .. 19 :: Integer]]
    st03In = wsStateData accWits tfWits.tfWitnessSetHash 0 WSD.resultPending 15_370 natComm natCtrlBefore ownScript WSD.resultPending
    st03Out = wsStateData accWits tfWits.tfWitnessSetHash 0 WSD.resultPending 15_370 natComm natCtrlAfter ownScript WSD.resultPending

    fSubVnp = forcedSubject tfWits.tfTxId forcedKeyB (Just (Constr 46 []))

-- =============================================================================
-- 37. redeemer_canonicity
-- =============================================================================

redeemerCanonicityRows :: TestTree
redeemerCanonicityRows =
  testGroup
    "37_redeemer_canonicity"
    [ spendRow
        fam
        "DirA"
        "step_02 31 KB Tier-3 redeemers + grammar cert + 15,502 B redeemer Data chunk hashing"
        "fraud_proofs/redeemer_canonicity/step_02.main.spend"
        step2Ps
        tx02Huge
        (Constr 1 [Constr 0 [I 0, I 0, openRedN, boolD False, some (I (refAtIdx tx02Huge grammarRef))]])
    , spendRow
        fam
        "DirA"
        "step_02_data 15,502 B redeemer Data 8,190 B 2-chunk window (64 nodes)"
        "fraud_proofs/redeemer_canonicity/step_02_data.main.spend"
        step2DataPs
        (contTx name [] stDataIn ownScript stDataOut)
        (Constr 1 [Constr 0 [I 0, I 0, B (BS.take 8_190 hugeRedSpan), List [], B "", I 64]])
    , finalizeRow
        fam
        "DirB"
        "step_03 Dir B Phase-8 compound fault convicting Phase-12 ValueNotPreserved (+ mints)"
        "fraud_proofs/redeemer_canonicity/step_03.main.spend"
        finalizerParams
        name
        (Constr 0 [Constr 0 [fSubVnp, B tfRed.tfWitnessSetHash, I 1], boolD False])
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
    , finalizeRow
        fam
        "DirB"
        "step_03 Dir B refuting false RedeemerMalformed on canonical redeemer (+ mints)"
        "fraud_proofs/redeemer_canonicity/step_03.main.spend"
        finalizerParams
        name
        (Constr 0 [Constr 0 [fSubMalf, B tfRed.tfWitnessSetHash, I 1], boolD True])
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
    ]
  where
    fam = "redeemer_canonicity"
    name = BS.pack [0, 0, 0, 0x28] <> hash28 0x37
    step2Ps = [B scanHash, B terminalHash, B (symbolBytes threadCs), B fpPolicy, B grammarPolicy]
    step2DataPs = [B terminalHash, B (symbolBytes threadCs)]

    reds31k = [hugeRedItem, hugeRedItem]
    tfRed = mkTxFixture baseBody {bRedeemers = reds31k}
    accRed = acceptedSubject tfRed.tfTxId
    (refsRed, carRed) = tier3FieldRefs tfRed 8
    gramRed = TxInInfo grammarRef (grammarCertOut tfRed.tfTxId 8 reds31k)
    openRedN = witnessOpening tfRed.tfCompactNormal tfRed.tfWitnessSetData carRed
    bnd1 = Constr 0 [accRed, B tfRed.tfWitnessSetHash, I 1]

    chunkHashesData raw =
      let c = fromInteger RC.dataChunkBytes
          go s
            | BS.null s = []
            | otherwise = let (h, t) = BS.splitAt c s in blake h : go t
       in List (B <$> go raw)
    dataSt cur root = Constr 0 [bnd1, I (toInteger (BS.length hugeRedSpan)), chunkHashesData hugeRedSpan, I cur, B root]
    stDataIn = dataSt 0 ""
    listFrameTrue = Constr 0 [boolD True]
    stDataOut = dataSt 64 (blake (serialise listFrameTrue <> ""))
    tx02Huge = contTx name (refsRed <> [gramRed]) bnd1 scanHash stDataIn

    fSubVnp = forcedSubject tfRed.tfTxId forcedKeyB (Just (Constr 46 []))
    fSubMalf = forcedSubject tfRed.tfTxId forcedKeyB (Just (Constr RC.redeemerMalformedReasonTag [I 1]))

-- =============================================================================
-- 38. execution_source_script_decoding (Direction-B-only family)
-- =============================================================================

executionSourceScriptDecodingRows :: TestTree
executionSourceScriptDecodingRows =
  testGroup
    "38_execution_source_script_decoding"
    [ forcedStep01Branch64Row
        fam
        "DirB"
        "step_01 ForcedSource tag 35 ExecutionNativeScriptMalformed (64-depth inline MPF)"
        "fraud_proofs/direct_script_derivation/step_01.main.spend"
        cat4
        380
        tfExec
        forcedKeyD
        (Just reason35)
        (\hdr -> Constr 0 [fSub35, hdr, B tfExec.tfCompactForced])
        (\s -> Constr 1 [Constr 0 [s]])
    , runMatrixCase
        fam
        "DirB"
        "bind_event 64-depth Branch MPF on event_to_step_root (+ mpf_chunked_verify)"
        bindEvTx
        [ ScriptRun "fraud_proofs/direct_script_derivation/bind_event.main.spend" [B terminalHash, B (symbolBytes threadCs)] (spendingContext bindEvTx ownRef)
        , ScriptRun "mpf_chunked_verify.verify.withdraw" [] (rewardingContext bindEvTx chunkCred)
        ]
    , finalizeRow
        fam
        "DirB"
        "terminal finalize Dir B tag 35 (+ thread burn + fraud_proof mint)"
        "fraud_proofs/execution_source_script_decoding/terminal.main.spend"
        finalizerParams
        name
        (Constr 0 [fSub35, Constr 0 [], B "", I 2])
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
    ]
  where
    fam = "execution_source_script_decoding"
    cat4 = [0, 0, 0, 35]
    reason35 = Constr 35 [I 0, I 0]
    tfExec = mkTxFixture baseBody {bScriptWits = [bigNativeItem]}
    fSub35 = forcedSubject tfExec.tfTxId forcedKeyB (Just reason35)

    evKeyD = Constr 1 [forcedKeyD]
    evValD = Constr 0 [I 2, Constr 1 []]
    evNeighs = mkBranch64Neighbors 381
    evPhasRoot = mkBranch64Root (serialise evKeyD) (serialise evValD) evNeighs
    hdrEv =
      Constr
        0
        [ B (bytes 32 0x90)
        , B emptyRoot
        , B emptyRoot
        , B (countedRoot 1 (bytes 32 0x44) 1)
        , B emptyRoot
        , B emptyRoot
        , B emptyRoot
        , B (countedRoot 5 evPhasRoot 3)
        , B emptyRoot
        , I 0
        , I 1
        , I 0
        , I 0
        , I 3
        , I 3
        , I 0
        , I 1_000
        , I 2_000
        , I 10
        , I 0
        , I 44
        , I 155_381
        , I 0
        , B (hash28 0x00)
        , B (hash28 0x01)
        , I 1
        ]
    name = threadNameFor cat4 hdrEv
    evRefs = mpfChunkRefIns evNeighs
    bindTx0 =
      (contTx name evRefs (Constr 0 [fSub35, hdrEv, B tfExec.tfCompactForced]) terminalHash (Constr 0 [fSub35, hdrEv, B tfExec.tfCompactForced, I 2]))
        { withdrawals = [(chunkCred, 0)]
        }
    evChunkIdxs = [refAtIdx bindTx0 (refAt 0x60 i) | i <- [0 .. 3]]
    evMem = Constr 0 [B evPhasRoot, evKeyD, evValD, Constr 1 [Constr 0 [List (I <$> evChunkIdxs)]]]
    evClaim = Constr 0 [Constr 0 [], B evPhasRoot, B (serialise evKeyD), B (blake256 (serialise evValD)), List (I <$> evChunkIdxs)]
    bindEvTx =
      bindTx0
        { redeemers =
            [ (Spending ownRef, Constr 1 [Constr 0 [I 0, I 0, evMem]])
            , (chunkPurp, evClaim)
            ]
        }

-- =============================================================================
-- 39. missing_script_source
-- =============================================================================

missingScriptSourceRows :: TestTree
missingScriptSourceRows =
  testGroup
    "39_missing_script_source"
    [ spendRow
        fam
        "DirA"
        "purpose_select Observe on 1,092 observers Tier-3 (index 1,091) -> source_lookup"
        "fraud_proofs/direct_script_derivation/purpose_select.main.spend"
        purpSelPs
        (contTx name refsObs biObs lookupHash selObs1091)
        (Constr 1 [Constr 1 [I 0, I 0, I 1091, openObs]])
    , spendRow
        fam
        "DirA"
        "purpose_select Mint on 908 policies Tier-3 (ordinal 907) -> mint_grammar"
        "fraud_proofs/direct_script_derivation/purpose_select.main.spend"
        purpSelPs
        (contTx name refsMint biMint mintGramHash mintSelOut)
        (Constr 1 [Constr 2 [I 0, I 0, I 907, openMint]])
    , spendRow
        fam
        "DirA"
        "observed_decision missing source -> claim_start"
        "fraud_proofs/missing_script_source/observed_decision.main.spend"
        [B claimStartHash, B (symbolBytes threadCs)]
        (contTx name [] authAbsent claimStartHash (Constr 0 [biObs, some (Constr 0 [authAbsent, boolD False]), Constr 0 []]))
        (Constr 1 [Constr 0 [I 0, I 0]])
    , spendRow
        fam
        "DirB"
        "family_entry Claim on ScriptSourceMissing -> claim_start"
        "fraud_proofs/missing_script_source/family_entry.main.spend"
        [B purpSelHash, B claimStartHash, B (symbolBytes threadCs)]
        (contTx name [] biRej claimStartHash (Constr 0 [biRej, none, Constr 0 []]))
        (Constr 1 [Constr 1 [I 0, I 0]])
    , finalizeRow
        fam
        "DirB"
        "claim_terminal Dir B refuting ScriptSourceMissing via SourcePresent (+ mints)"
        "fraud_proofs/direct_script_derivation/claim_terminal.main.spend"
        finalizerParams
        name
        (Constr 0 [Constr 0 [biRej, none, Constr 0 []], Constr 4 [authPresent]])
        []
        (\i o p -> Constr 1 [Constr 0 [I i, I o, I p]])
    ]
  where
    fam = "missing_script_source"
    name = BS.pack [0, 0, 0, 0x2d] <> hash28 0x39
    lookupHash = hash28 0x71
    spendSelHash = hash28 0x72
    mintGramHash = hash28 0x74
    recStartHash = hash28 0x76
    purpSelHash = hash28 0x1b
    claimStartHash = hash28 0xfc
    purpSelPs = [B lookupHash, B spendSelHash, B mintGramHash, B recStartHash, B (symbolBytes threadCs), B fpPolicy]

    srcIdx = Constr 0 [B (bytes 32 0x77), I 1]
    boundV1D subj compact = Constr 0 [subj, B compact, Constr 0 [boolD False], B (bytes 32 0xaa)]

    tfObs = mkTxFixture baseBody {bObservers = obs1092DirA}
    bObs = boundV1D (acceptedSubject tfObs.tfTxId) tfObs.tfCompactNormal
    biObs = Constr 0 [bObs, srcIdx]
    (refsObs, carObs) = tier3FieldRefs tfObs 3
    openObs = bodyOpening tfObs.tfCompactNormal carObs
    coordObs = Constr 0 [I 2, I 1091]
    selObs1091 = Constr 0 [bObs, srcIdx, coordObs, some (Constr 0 [coordObs, B (obsAt 1090), B (obsAt 1090)])]
    authAbsent = Constr 0 [selObs1091, none]

    tfMint = mkTxFixture baseBody {bMint = mint908}
    bMint = boundV1D (acceptedSubject tfMint.tfTxId) tfMint.tfCompactNormal
    biMint = Constr 0 [bMint, srcIdx]
    (refsMint, carMint) = tier3FieldRefs tfMint 5
    openMint = bodyOpening tfMint.tfCompactNormal carMint
    gcMint0 = grammarCpAt tfMint.tfTxId 5 mint908 0
    mintSelOut = Constr 0 [srcIdx, Constr 0 [Constr 0 [bMint, I 5, Constr 0 [], B (grammarDigest gcMint0)], I 907, B "", none, boolD False]]

    bRej = boundV1D (forcedSubject tfObs.tfTxId forcedKeyB (Just (Constr 31 [I 2, I 1091]))) tfObs.tfCompactForced
    biRej = Constr 0 [bRej, srcIdx]
    plutusSrc = Constr 0 [I 6, I 0, B "\x00", I 3, B (obsAt 1090), I 2, B (bytes 32 0x44)]
    authPresent = Constr 0 [Constr 0 [bRej, srcIdx, coordObs, some (Constr 0 [coordObs, B (obsAt 1090), B (obsAt 1090)])], some plutusSrc]

-- =============================================================================
-- 40. missing_redeemer
-- =============================================================================

missingRedeemerRows :: TestTree
missingRedeemerRows =
  testGroup
    "40_missing_redeemer"
    [ spendRow
        fam
        "DirA"
        "step_02 opens 32.1 KB Tier-3 redeemers -> step_03"
        "fraud_proofs/missing_redeemer/step_02.main.spend"
        [B nextHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsR32 authV3 nextHash stGram0)
        (Constr 1 [Constr 0 [I 0, I 0, openR32]])
    , spendRow
        fam
        "DirA"
        "step_03 scanBatch=16 grammar certification on 32.1 KB Tier-3 redeemers"
        "fraud_proofs/missing_redeemer/step_03.main.spend"
        [B nextHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsR32 stGram0 ownScript stGram16)
        (Constr 1 [Constr 0 [I 0, I 0, openR32, B gcR0, I 16]])
    , spendRow
        fam
        "DirA"
        "step_04 Scan scanBatch=16 across 16 KB chunked redeemer in 32.1 KB Tier-3 field 8"
        "fraud_proofs/missing_redeemer/step_04.main.spend"
        [B claimStartHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsR32 stWalk0 ownScript stWalk16)
        (Constr 1 [Constr 0 [Constr 0 [I 0, I 0, openR32, B wcR0, I 16]]])
    , spendRow
        fam
        "DirB"
        "family_entry Claim on RedeemerMissing -> claim_start"
        "fraud_proofs/missing_redeemer/family_entry.main.spend"
        [B purpSelHash, B claimStartHash, B (symbolBytes threadCs)]
        (contTx name [] biRej claimStartHash (Constr 0 [biRej, none, Constr 0 []]))
        (Constr 1 [Constr 1 [I 0, I 0]])
    ]
  where
    fam = "missing_redeemer"
    name = BS.pack [0, 0, 0, 0x3c] <> hash28 0x40
    claimStartHash = hash28 0x52
    purpSelHash = hash28 0x56
    shA = hash28 0x31
    srcIdx = Constr 0 [B emptyRoot, I 0]

    itemsR32 = chunkedRedeemerItem 0 0 : [redeemerItem 1 i | i <- [1 .. 15]] <> [chunkedRedeemerItem 6 99]
    tfR32 = mkTxFixture baseBody {bRedeemers = itemsR32}
    bR32 = Constr 0 [acceptedSubject tfR32.tfTxId, B tfR32.tfCompactNormal, Constr 0 [boolD False], B (bytes 32 0x44)]
    (refsR32, carR32) = tier3FieldRefs tfR32 8
    openR32 = witnessOpening tfR32.tfCompactNormal tfR32.tfWitnessSetData carR32

    cTarget = Constr 0 [I 3, I 99]
    authV3 =
      Constr
        0
        [ Constr 0 [bR32, srcIdx, cTarget, some (Constr 0 [cTarget, B shA, B shA])]
        , some (Constr 0 [I 6, I 0, B "\x00", I 3, B shA, I 8, B (bytes 32 0x44)])
        ]
    curD ph dg = Constr 0 [bR32, I 8, Constr ph [], B dg]
    scanStD c fnd comp = Constr 0 [authV3, Constr 0 [c, cTarget, boolD fnd, boolD comp]]

    gcR0 = grammarCpAt tfR32.tfTxId 8 itemsR32 0
    gcR16 = grammarCpAt tfR32.tfTxId 8 itemsR32 16
    wcR0 = walkCpAt tfR32.tfTxId 8 itemsR32 0
    wcR16 = walkCpAt tfR32.tfTxId 8 itemsR32 16
    stGram0 = scanStD (curD 0 (grammarDigest gcR0)) False False
    stGram16 = scanStD (curD 0 (grammarDigest gcR16)) False False
    stWalk0 = scanStD (curD 1 (walkDigest wcR0)) False False
    stWalk16 = scanStD (curD 1 (walkDigest wcR16)) False False

    bRej = Constr 0 [forcedSubject tfR32.tfTxId forcedKeyB (Just (Constr 32 [I 3, I 99])), B tfR32.tfCompactForced, Constr 0 [boolD False], B (bytes 32 0x44)]
    biRej = Constr 0 [bRej, srcIdx]

-- =============================================================================
-- 41. unused_redeemer
-- =============================================================================

unusedRedeemerRows :: TestTree
unusedRedeemerRows =
  testGroup
    "41_unused_redeemer"
    [ spendRow
        fam
        "DirA"
        "family_entry opens 32.1 KB Tier-3 redeemers -> redeemer_grammar"
        "fraud_proofs/unused_redeemer/family_entry.main.spend"
        [B gramStepHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsR32 biR32 gramStepHash stGram0)
        (Constr 1 [Constr 0 [I 0, I 0, I 15, I 1, I 15, openR32]])
    , spendRow
        fam
        "DirA"
        "redeemer_grammar scanBatch=16 on 32.1 KB Tier-3 redeemers"
        "fraud_proofs/unused_redeemer/redeemer_grammar.main.spend"
        [B scanHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsR32 stGram0 ownScript stGram16)
        (Constr 1 [Constr 0 [I 0, I 0, openR32, B gcR0, I 16]])
    , spendRow
        fam
        "DirA"
        "redeemer_scan Scan scanBatch=16 across 16 KB chunked item hitting index 15"
        "fraud_proofs/unused_redeemer/redeemer_scan.main.spend"
        [B claimStartHash, B terminalHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name refsR32 stWalk0 ownScript stWalk16Hit)
        (Constr 1 [Constr 0 [Constr 0 [I 0, I 0, openR32, B wcR0, I 16]]])
    , spendRow
        fam
        "DirB"
        "redeemer_scan Finish Dir B out-of-range -> claim_terminal (RedeemerOutOfRange)"
        "fraud_proofs/unused_redeemer/redeemer_scan.main.spend"
        [B claimStartHash, B terminalHash, B (symbolBytes threadCs), B fpPolicy]
        (contTx name [] stOorDone terminalHash outOorFinal)
        (Constr 1 [Constr 1 [I 0, I 0]])
    ]
  where
    fam = "unused_redeemer"
    name = BS.pack [0, 0, 0, 0x3b] <> hash28 0x41
    gramStepHash = hash28 0x51
    claimStartHash = hash28 0x52
    srcIdx = Constr 0 [B emptyRoot, I 0]

    itemsR32 = chunkedRedeemerItem 0 0 : [redeemerItem 1 i | i <- [1 .. 15]] <> [chunkedRedeemerItem 6 99]
    tfR32 = mkTxFixture baseBody {bRedeemers = itemsR32}
    bR32 = Constr 0 [acceptedSubject tfR32.tfTxId, B tfR32.tfCompactNormal, Constr 0 [boolD False], B (bytes 32 0x44)]
    biR32 = Constr 0 [bR32, srcIdx]
    (refsR32, carR32) = tier3FieldRefs tfR32 8
    openR32 = witnessOpening tfR32.tfCompactNormal tfR32.tfWitnessSetData carR32

    curD b ph dg = Constr 0 [b, I 8, Constr ph [], B dg]
    wStD bi rIdx pTag pIdx c rep rch comp = Constr 0 [bi, I rIdx, I pTag, I pIdx, c, boolD rep, boolD rch, boolD comp]

    gcR0 = grammarCpAt tfR32.tfTxId 8 itemsR32 0
    gcR16 = grammarCpAt tfR32.tfTxId 8 itemsR32 16
    wcR0 = walkCpAt tfR32.tfTxId 8 itemsR32 0
    wcR16 = walkCpAt tfR32.tfTxId 8 itemsR32 16
    wcR17 = walkCpAt tfR32.tfTxId 8 itemsR32 17

    stGram0 = wStD biR32 15 1 15 (curD bR32 0 (grammarDigest gcR0)) False False False
    stGram16 = wStD biR32 15 1 15 (curD bR32 0 (grammarDigest gcR16)) False False False
    stWalk0 = wStD biR32 15 1 15 (curD bR32 1 (walkDigest wcR0)) False False False
    stWalk16Hit = wStD biR32 15 1 15 (curD bR32 1 (walkDigest wcR16)) False True False

    bRej = Constr 0 [forcedSubject tfR32.tfTxId forcedKeyB (Just (Constr 34 [I 20])), B tfR32.tfCompactForced, Constr 0 [boolD False], B (bytes 32 0x44)]
    biRej = Constr 0 [bRej, srcIdx]
    stOorDone = wStD biRej 20 0 0 (curD bRej 1 (walkDigest wcR17)) False False True
    outOorFinal = Constr 0 [Constr 0 [biRej, none, Constr 1 [I 20, Constr 0 [I 0, I 0]]], Constr 8 []]

-- Top-level test tree ---------------------------------------------------------

tests :: TestTree
tests =
  testGroup
    "AdversarialMatrix.Slice3 (families 28-41)"
    [ observerOrderInvalidRows
    , observersForbiddenRows
    , outputRefScriptDecodingRows
    , daalRows
    , mintDeclaredAssetLimitRows
    , mintItemNonCanonicalRows
    , scriptIntegrityHashMissingRows
    , scriptIntegrityHashMismatchRows
    , witnessScriptDecodingRows
    , redeemerCanonicityRows
    , executionSourceScriptDecodingRows
    , missingScriptSourceRows
    , missingRedeemerRows
    , unusedRedeemerRows
    ]
