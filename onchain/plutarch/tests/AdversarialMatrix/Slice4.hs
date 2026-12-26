{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Single-party adversarial worst-case ExUnits & L1 transaction-size matrix
for Slice-4 fault-proof families (#42–#54):

42. @unused_script_witness@ (Dir A + Dir B on 32 KB @script_witnesses@)
43. @receive_purpose_language@ (Dir A + Dir B on 16 KB script / 32 KB redeemers)
44. @direct_script_derivation@ (hottest steps across 819 inputs / 1,092 observers / 908 mint / 32 KB scripts / 64-depth MPF)
45. @mint_authorization@ (hottest steps: @step_02@, @step_03@ @StartUnsatisfied@ on 32 KB script + 318 signers, @evaluate@ 16 ops x 318 signers, @witness_scan@ 32 KB, @step_04@ 819 inputs + 64-depth MPF)
46. @execution_native_script_invalid@ (Dir A + Dir B on 32 KB native script + 318 address witnesses + 819 inputs + 64-depth MPF)
47. @value_not_preserved@ (Staged Union across 819 inputs / 16 KB 1,200-asset output / 908 mint policies / @ForcedTxValid@ Dir A & Dir B + 64-depth MPF)
48. @transition_trace@ (4x 64-depth Branch MPF via @StructuredDataCarriage@ across @route_v1@, all 6 direct finals, @accepted_transaction_v1@, @deposit_v1@, co-executing mints & yield observers)
49. @fabricated_deposit@ (Arm 1 @16,385 B@ oversized + @15,000 B@ 512-node @RefInlineData@ + 64-depth Branch MPF + @mpf_chunked_verify@)
50. @fabricated_withdrawal@ (Arm 1 @16,385 B@ oversized + @15,000 B@ 512-node @RefInlineData@ + @~4,800 B@ under-cap decoded leaf + 64-depth Branch MPF + @mpf_chunked_verify@)
51. @withdrawal_mistag@ (Dir A + Dir B on 64-depth Branch MPF + max 100-policy @WithdrawalInfo@ via @StructuredDataCarriage@)
52. @double_withdraw@ (Arm 1 @StructuredEvidence@ on 2x 64-depth Branch MPF + oversized ~10 KB @WithdrawalInfo@)
53. @withdrawn_input@ (@step_01@ @mpf_chunked_verify@ + @step_02@ 819 spend inputs + @step_03@ @StructuredEvidence@ 64-depth MPF)
54. @withdrawn_reference_input@ (@step_01@ @mpf_chunked_verify@ + @step_02@ 819 ref inputs + @step_03@ @StructuredEvidence@ 64-depth MPF)
-}
module AdversarialMatrix.Slice4 (tests) where

import AdversarialMatrix.Common (
  ScriptRun (..),
  blake256,
  mkBranch64Neighbors,
  mkBranch64Root,
  mkBranch64StepChunks,
  runMatrixCase,
  serialise,
  splitBy,
 )
import Data.Bits (testBit, xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (elemIndex, findIndex, sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word8)
import Kernels.LedgerOutput.Model (
  Addr (..),
  Desc (..),
  Output (..),
  Summary (..),
  assembleM,
  encodeDesc,
  encodeOutput,
  l2Policy,
 )
import Kernels.LoProof1Model (
  assetLeafHashM,
  boundedItemCommitmentM,
  cborBytes,
  cborUint,
  frontierCommitmentM,
  hashChunkM,
  peaksOfM,
 )
import Kernels.NativeTxSupport (
  arrayHeader,
  be,
  certIn,
  certifiedC,
  encItem,
  fieldOf,
  fpH,
  grammarCheckpoint,
  grammarDigest,
  split,
  walkCheckpoint,
  walkDigest,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.FabricatedEvents (
  fabricatedDepositCategoryId,
  fabricatedWithdrawalCategoryId,
 )
import Midgard.FaultProof.MintAuthorization.Engine (
  directionScriptAbsent,
  directionScriptUnsatisfied,
 )
import Midgard.FaultProof.ReceivePurposeLanguage (
  receivePurposePlutusV3ForbiddenReasonTag,
 )
import Midgard.FaultProof.TransitionTrace.Proof (
  depositProjectionRole,
  depositReplayRole,
  l1EventYieldRole,
  l2ReplayRole,
 )
import Midgard.FaultProof.UnusedScriptWitness (unusedScriptWitnessReasonTag)
import Midgard.Lib.TransitionTrace (eventToStepRootDomain, transitionTraceRootDomain)
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  Data (..),
  Extended (..),
  Interval (..),
  LowerBound (..),
  POSIXTime (..),
  POSIXTimeRange,
  PubKeyHash (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TxInInfo (..),
  TxInfo (..),
  TxOut (..),
  TxOutRef,
  UpperBound (..),
  toBuiltin,
  toData,
 )
import PlutusTx.AssocMap qualified as AssocMap
import Test.Tasty (TestTree, testGroup)
import Testing.Tx (
  Tx (..),
  adaValue,
  emptyTx,
  mintingContext,
  rewardingContext,
  spendingContext,
  txInfo,
  value,
 )
import Validators.FaultProofs.ScriptDecodingModel (
  FrameM (..),
  frameDataM,
  hashFrameM,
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
import Validators.FaultProofs.SubjectFixture (TxFixture (..))
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.TransitionTraceModel qualified as TTM

-- Top-level entry point -------------------------------------------------------

tests :: TestTree
tests =
  testGroup
    "Slice 4 (#42-#54)"
    [ unusedScriptWitnessMatrix
    , receivePurposeLanguageMatrix
    , directScriptDerivationMatrix
    , mintAuthorizationMatrix
    , executionNativeScriptInvalidMatrix
    , valueNotPreservedMatrix
    , transitionTraceMatrix
    , fabricatedDepositMatrix
    , fabricatedWithdrawalMatrix
    , withdrawalMistagMatrix
    , doubleWithdrawMatrix
    , withdrawnInputMatrix
    , withdrawnReferenceInputMatrix
    ]

-- Shared constants & low-level builders ---------------------------------------

catalogueHash :: ByteString
catalogueHash = SF.hash28 0xca

threadMintParams :: [Data]
threadMintParams = [B catalogueHash, B SF.hubHash]

proofMintParams :: [Data]
proofMintParams = [B (SF.symbolBytes roles.threadPolicy)]

chunkVerifyCred :: Credential
chunkVerifyCred =
  ScriptCredential (ScriptHash (toBuiltin preprodTesting.mpfChunkedVerifyValidatorHash))

nullHash32 :: ByteString
nullHash32 = BS.replicate 32 0

nibbleAt :: ByteString -> Int -> Int
nibbleAt bs idx =
  let b = fromIntegral (BS.index bs (idx `div` 2))
   in if even idx then b `div` 16 else b `mod` 16

merkle16 :: [ByteString] -> Int -> ByteString -> ByteString
merkle16 sibs branch me =
  case sibs of
    [s8, s4, s2, s1] ->
      let h0 = if testBit branch 0 then blake256 (s1 <> me) else blake256 (me <> s1)
          h1 = if testBit branch 1 then blake256 (s2 <> h0) else blake256 (h0 <> s2)
          h2 = if testBit branch 2 then blake256 (s4 <> h1) else blake256 (h1 <> s4)
       in if testBit branch 3 then blake256 (s8 <> h2) else blake256 (h2 <> s8)
    _ -> error "Slice4.merkle16: expected 4 siblings"

-- | Even-depth Branch MPF neighbors (@k@ layers of 128 B).
mkBranchKNeighbors :: Int -> Int -> [ByteString]
mkBranchKNeighbors k seed =
  [ BS.concat [blake256 (BS.pack [fromIntegral seed, fromIntegral i, fromIntegral j]) | j <- [0 .. 3 :: Int]]
  | i <- [0 .. k - 1]
  ]

-- | Even-depth Branch MPF root for @(keyBytes, valBytes)@ at depth @k@ (2..64 even).
mkBranchKRoot :: ByteString -> ByteString -> [ByteString] -> ByteString
mkBranchKRoot keyBytes valBytes neighs =
  let k = length neighs
      path = blake256 keyBytes
      leafH = blake256 (BS.cons 0xff (BS.drop (k `div` 2) path) <> blake256 valBytes)
      stepAt cur (idx, n128) =
        let nib = nibbleAt path idx
            sibs = [BS.take 32 (BS.drop (32 * j) n128) | j <- [0 .. 3]]
         in blake256 (merkle16 sibs nib cur)
   in foldl stepAt leafH (reverse (zip [0 .. k - 1] neighs))

mkBranchSteps :: [ByteString] -> [Data]
mkBranchSteps neighs = [Constr 0 [I 0, B n] | n <- neighs]

-- | Two-leaf depth-64 Branch MPF root & step lists sharing one root.
mkTwoLeafBranch64 :: (ByteString, ByteString) -> Int -> (ByteString, ByteString) -> Int -> (ByteString, [Data], [Data])
mkTwoLeafBranch64 (k1, v1) s1 (k2, v2) s2 =
  TTM.mkTwoLeafBranch64Roots
    k1
    v1
    (TTM.mkBranch64Neighbors (fromIntegral s1))
    k2
    v2
    (TTM.mkBranch64Neighbors (fromIntegral s2))

-- | General Validation-Merkle MMR siblings for @leafIdx@ among @leaves@.
mmrSiblings :: [ByteString] -> Int -> [ByteString]
mmrSiblings leaves0 idx0 = go leaves0 idx0
  where
    hashBr l r = blake256 ("MidgardValidationMerkleBranchV1" <> l <> r)
    pairUp (a : b : rest) = hashBr a b : pairUp rest
    pairUp _ = []
    go xs idx =
      let n = length xs
       in if odd n && idx == n - 1
            then []
            else
              let sib = xs !! (idx `xor` 1)
                  evenPart = if odd n then take (n - 1) xs else xs
               in sib : go (pairUp evenPart) (idx `div` 2)

-- | General @ChunkProofV1@ supporting any number of 4,095 B chunks (e.g. 8 chunks = 32 KB).
chunkProofAtN :: Integer -> Integer -> ByteString -> Int -> Data
chunkProofAtN fieldIdx itemIdx raw idx =
  let (_, peaks, chunks) = boundedItemCommitmentM fieldIdx itemIdx raw
      leaves = [hashChunkM fieldIdx itemIdx (toInteger i) c | (i, c) <- zip [0 :: Int ..] chunks]
      sibs = mmrSiblings leaves idx
   in Constr
        0
        [ I 1
        , I fieldIdx
        , I itemIdx
        , I (toInteger (BS.length raw))
        , I (toInteger idx)
        , B (chunks !! idx)
        , List [Constr 0 [I h, B d] | (h, d) <- peaks]
        , List (B <$> sibs)
        ]

-- | Reference input holding an arbitrary inline @Data@ datum.
dataRefIn :: Word8 -> Integer -> Data -> TxInInfo
dataRefIn tag idx d =
  TxInInfo
    (refAt tag idx)
    (TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin (SF.hash28 0x67)))) Nothing) (adaValue 2_000_000) (inline d) Nothing)

-- | Compute sorted index of a @TxOutRef@ inside @txInfoReferenceInputs@.
refIdxOf :: Tx -> TxOutRef -> Integer
refIdxOf tx r =
  let rs = txInInfoOutRef <$> txInfoReferenceInputs (txInfo tx)
   in toInteger (fromMaybe (error "Slice4.refIdxOf: missing ref") (elemIndex r rs))

-- | Compute sorted index of @ownRef@ inside @txInfoInputs@.
ownInIdx :: Tx -> Integer
ownInIdx tx =
  let is = txInInfoOutRef <$> txInfoInputs (txInfo tx)
   in toInteger (fromMaybe (error "Slice4.ownInIdx: missing ownRef") (elemIndex ownRef is))

-- | Compute output index matching @addr@.
outIdxOf :: Address -> Tx -> Integer
outIdxOf addr tx =
  toInteger (fromMaybe (error "Slice4.outIdxOf: missing output") (findIndex (\o -> txOutAddress o == addr) tx.outputs))

-- | Compute sorted redeemer index for @purpose@ once all redeemers are present.
redIdxOf :: Tx -> ScriptPurpose -> Integer
redIdxOf tx p =
  let ks = fst <$> AssocMap.toList (txInfoRedeemers (txInfo tx))
   in toInteger (fromMaybe (error "Slice4.redIdxOf: missing redeemer") (elemIndex p ks))

-- | Build a single-spend step tx + single 'ScriptRun'.
stepRun ::
  ByteString ->
  [TxInInfo] ->
  Data ->
  ByteString ->
  Data ->
  Text ->
  [Data] ->
  (Tx -> Data) ->
  (Tx, [ScriptRun])
stepRun tName refs inSt destHash outSt title params mkRed =
  let base =
        emptyTx
          { inputs = [SF.threadIn tName (stepDatum (some inSt))]
          , referenceInputs = refs
          , outputs = [SF.nextOut destHash tName (stepDatum (some outSt))]
          , signatories = [prover]
          }
      tx = base {redeemers = [(Spending ownRef, mkRed base)]}
   in (tx, [ScriptRun title params (spendingContext tx ownRef)])

-- | Build a finalizing tx co-executing the finalizer spend validator,
-- @computation_thread.mint.mint@, and @fraud_proof.mint.mint@ (plus any extra
-- withdrawals/scripts).
finalizeRun ::
  ByteString ->
  Data ->
  [TxInInfo] ->
  [(Credential, Integer)] ->
  [(ScriptPurpose, Data)] ->
  Text ->
  [Data] ->
  (Tx -> Data) ->
  [Tx -> ScriptRun] ->
  (Tx, [ScriptRun])
finalizeRun tName st refs wds extraReds title params mkSpendRed extraRuns =
  let proofOutD = Constr 0 [B (SF.hash28 0xb0)]
      proofOut =
        TxOut
          roles.proofAddress
          (value SF.threadLovelace [(roles.proofPolicy, SF.tn tName, 1)])
          (inline proofOutD)
          Nothing
      tx0 =
        emptyTx
          { inputs = [SF.threadIn tName (stepDatum (some st))]
          , referenceInputs = refs
          , outputs = [proofOut]
          , mint =
              [ (roles.threadPolicy, SF.tn tName, -1)
              , (roles.proofPolicy, SF.tn tName, 1)
              ]
          , withdrawals = wds
          , redeemers =
              [ (Spending ownRef, I 0)
              , (Minting roles.threadPolicy, Constr 1 [B tName])
              , (Minting roles.proofPolicy, I 0)
              ]
                <> extraReds
          }
      tMintIdx = redIdxOf tx0 (Minting roles.threadPolicy)
      pRed = Constr 0 [B tName, I tMintIdx]
      tx1 =
        tx0
          { redeemers =
              (Minting roles.proofPolicy, pRed)
                : filter ((/= Minting roles.proofPolicy) . fst) tx0.redeemers
          }
      sRed = mkSpendRed tx1
      tx =
        tx1
          { redeemers =
              (Spending ownRef, sRed)
                : filter ((/= Spending ownRef) . fst) tx1.redeemers
          }
      runs =
        [ ScriptRun title params (spendingContext tx ownRef)
        , ScriptRun "computation_thread.mint.mint" threadMintParams (mintingContext tx roles.threadPolicy)
        , ScriptRun "fraud_proof.mint.mint" proofMintParams (mintingContext tx roles.proofPolicy)
        ]
          <> fmap ($ tx) extraRuns
   in (tx, runs)

-- | Build Tier-3 @FieldPreimageCertificate@ + chunk reference inputs and a
-- dynamic carriage builder that computes exact sorted ref indices on any @Tx@.
mkTier3Field :: TxFixture -> Integer -> ([TxInInfo], Tx -> Data)
mkTier3Field tf fi =
  let preimage = tf.tfFields !! fromInteger fi
      parts = split preimage
      chunkRefs = [refAt 0x45 n | n <- [0 .. toInteger (length parts) - 1]]
      chunkIns = [dataRefIn 0x45 n (B c) | (n, c) <- zip [0 ..] parts]
      cDatum =
        Constr
          0
          [ B (bytes 28 0x66)
          , B tf.tfTxId
          , I fi
          , B (blake256 preimage)
          , I (toInteger (BS.length preimage))
          , List (B . blake256 <$> parts)
          ]
      cIn = certIn 1 cDatum
      cRef = txInInfoOutRef cIn
      mkCarr tx = certifiedC (refIdxOf tx cRef) (refIdxOf tx <$> chunkRefs)
   in (cIn : chunkIns, mkCarr)

-- | Independent checkpoint helpers.
fieldOffsets :: [ByteString] -> [Integer]
fieldOffsets items =
  let hdrLen = toInteger (BS.length (arrayHeader (length items)))
   in scanl (\acc item -> acc + toInteger (BS.length (encItem item))) hdrLen items

grammarCpAt :: ByteString -> Integer -> [ByteString] -> Int -> ByteString
grammarCpAt tid fi items idx =
  let raw = fieldOf items
      offs = fieldOffsets items
   in grammarCheckpoint tid fi (blake256 raw) (toInteger (BS.length raw)) (toInteger (length items)) (toInteger idx) (offs !! idx)

walkCpAt :: ByteString -> Integer -> [ByteString] -> Int -> ByteString
walkCpAt tid fi items idx =
  let raw = fieldOf items
      offs = fieldOffsets items
   in walkCheckpoint tid fi (toInteger (BS.length raw)) (toInteger (length items)) (toInteger idx) (offs !! idx)

-- | Canonical @MidgardVersionedScript@ item: @[langTag, bytes(body)]@.
versionedScriptItem :: Integer -> ByteString -> ByteString
versionedScriptItem tag body = "\x82" <> cborUint tag <> cborBytes body

versionedScriptHash :: Integer -> ByteString -> ByteString
versionedScriptHash tag body = SF.blake224 (BS.cons (fromInteger tag) body)

-- | Canonical mint item with empty asset name: @[policy_id(28), {h'': 1}]@ (34 B -> encItem 36 B).
-- 908 distinct policies fit in 3 + 908 * 36 = 32,691 B <= 32,768 B.
mintPolicyItemMin :: ByteString -> ByteString
mintPolicyItemMin pol = "\x82\x58\x1c" <> pol <> "\xa1\x40\x01"

-- | Distinct sorted 28-byte hashes @[0..n-1]@.
distinctHash28s :: Word8 -> Int -> [ByteString]
distinctHash28s prefix n =
  [ BS.singleton prefix <> BS.replicate 25 0 <> be 2 (toInteger i)
  | i <- [0 .. n - 1]
  ]

-- | 819 canonical spend/ref input items (3 + 819 * 40 = 32,763 B <= 32,768 B).
maxSpendInputs819 :: [ByteString]
maxSpendInputs819 =
  [SF.inputItem (bytes 30 0x11 <> be 2 (toInteger i)) (toInteger (i `mod` 64)) | i <- [0 .. 818 :: Int]]

-- | 1,092 distinct observer hashes (3 + 1092 * 30 = 32,763 B <= 32,768 B).
maxObservers1092 :: [ByteString]
maxObservers1092 = distinctHash28s 0x41 1092

-- | 908 distinct mint policy items (3 + 908 * 36 = 32,691 B <= 32,768 B).
maxMintPolicies908 :: ([ByteString], [ByteString])
maxMintPolicies908 =
  let pols = distinctHash28s 0x51 908
   in (pols, mintPolicyItemMin <$> pols)

-- | 318 address witnesses (3 + 318 * 103 = 32,757 B <= 32,768 B) with sorted vkey hashes.
maxAddrWitnesses318 :: ([ByteString], [ByteString])
maxAddrWitnesses318 =
  let pairs =
        sortOn
          fst
          [ let vk = blake256 ("vk318:" <> be 2 (toInteger i))
                vkh = SF.blake224 vk
                sig = bytes 64 (fromIntegral (i `mod` 251 + 1))
             in (vkh, SF.witnessItem vk sig)
          | i <- [0 .. 317 :: Int]
          ]
   in (fst <$> pairs, snd <$> pairs)

-- | Exact 32,768 B canonical native script @any([sig(u_0)..sig(u_1022), after(2^32), before(2^32), after(256)])@.
-- 5 B header + 1023 * 32 B sigs + 11 B + 11 B + 5 B = 32,768 B (1,026 children).
maxNativeScript32KB :: ([ByteString], ByteString)
maxNativeScript32KB =
  let uKeys = [BS.pack [0xff, 0xfe] <> BS.replicate 24 0xaa <> be 2 (toInteger i) | i <- [0 .. 1022 :: Int]]
      sigs = ["\x82\x00\x58\x1c" <> k | k <- uKeys]
      tailNodes =
        [ "\x82\x04\x1b" <> be 8 4_294_967_296 -- 11 B
        , "\x82\x05\x1b" <> be 8 4_294_967_296 -- 11 B
        , "\x82\x04\x19\x01\x00" -- 5 B
        ]
      script = "\x82\x02\x99\x04\x02" <> mconcat sigs <> mconcat tailNodes
   in (uKeys, script)

-- | Canonical @LedgerOutputCommitmentV1@ descriptor with custom output_index,
-- address, optional reference script language, and optional asset list.
descriptorCbor :: Integer -> ByteString -> Integer -> Integer -> ByteString -> [(ByteString, ByteString, Integer)] -> ByteString
descriptorCbor outIdx addr coin refLang refHash assets =
  let rA = bytes 32 0x44
      summary = "\x83\x58\x20" <> rA <> "\x01\x01"
      leaves = [assetLeafHashM p nm q | (p, nm, q) <- assets]
      cnt = toInteger (length leaves)
      fComm = frontierCommitmentM cnt (peaksOfM leaves)
      (langEnc, rH, rLen, rComm) =
        if refLang == -1
          then ("\x20", "", 0 :: Integer, "")
          else (cborUint refLang, refHash, 4, rA)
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
        <> "\x05"
        <> langEnc
        <> cborBytes rH
        <> cborUint rLen
        <> cborBytes rComm
        <> summary
        <> summary
        <> summary

-- | Shared hub oracle & state queue ref builders (matching SubjectFixture / FabricatedEvents).
hubRefInStd :: ByteString -> ByteString -> TxInInfo
hubRefInStd hHash sqH =
  TxInInfo SF.hubRef $
    TxOut
      (SF.scriptAddress hHash)
      (value 2_000_000 [(SF.cs hHash, SF.tn "MIDGARD_HUB_ORACLE", 1)])
      (inline (Constr 0 hubFields))
      Nothing
  where
    misc = SF.hash28 0x58
    hubFields =
      fmap B [misc, misc, misc, misc, sqH, misc, misc, misc, misc, misc]
        <> replicate 11 (toData (SF.scriptAddress misc))
        <> [B misc, B misc, toData (SF.scriptAddress misc)]

blockRefInStd :: ByteString -> Data -> TxInInfo
blockRefInStd sqH hdr =
  let hh = SF.blake224 (serialise hdr)
   in TxInInfo SF.blockRef $
        TxOut
          (SF.scriptAddress sqH)
          (value 2_000_000 [(SF.cs sqH, SF.tn ("MBLC" <> hh), 1)])
          (inline (Constr 0 [Constr 1 [Constr 0 [hdr, I 1_700_000_000_000, B (bytes 32 0xdc), none, none]], none]))
          Nothing

closedRange :: Integer -> Integer -> POSIXTimeRange
closedRange lo hi =
  Interval
    (LowerBound (Finite (POSIXTime lo)) True)
    (UpperBound (Finite (POSIXTime hi)) True)

-- | Shared DSD / USW / RPL / ENSI wire constructors.
boundV1D :: Data -> ByteString -> Bool -> ByteString -> Data
boundV1D subj compact netMis preRoot = Constr 0 [subj, B compact, Constr 0 [SF.boolD netMis], B preRoot]

sourceIndexD :: ByteString -> Integer -> Data
sourceIndexD r n = Constr 0 [B r, I n]

boundIndexD :: Data -> Data -> Data
boundIndexD b idx = Constr 0 [b, idx]

cursorD :: Data -> Integer -> Integer -> ByteString -> Data
cursorD b fi ph cp = Constr 0 [b, I fi, Constr ph [], B cp]

factsD :: Integer -> Data -> Bool -> Data
factsD bm probeOpt reached = Constr 0 [I bm, probeOpt, SF.boolD reached]

coordD :: Integer -> Integer -> Data
coordD k i = Constr 0 [I k, I i]

purposeV1D :: Data -> ByteString -> ByteString -> Data
purposeV1D c sh subj = Constr 0 [c, B sh, B subj]

sourceV1D :: Integer -> Integer -> ByteString -> Integer -> ByteString -> Integer -> ByteString -> Data
sourceV1D fi ii sk lang sh len comm = Constr 0 [I fi, I ii, B sk, I lang, B sh, I len, B comm]

-- | StructuredDataCarriage builders.
sdcRef :: Integer -> Data
sdcRef i = Constr 0 [I i]

sdcConstr :: Integer -> Data -> Data
sdcConstr tag fs = Constr 1 [I tag, fs]

sdcListItems :: [Data] -> Data
sdcListItems xs = Constr 2 [List xs]

sdcListParts :: [Data] -> Data
sdcListParts xs = Constr 5 [List xs]

sdcStruct :: Data -> Data
sdcStruct t = Constr 1 [t]

-- | Build a 4-chunk @mpf_chunked_verify.verify.withdraw@ bundle for a 64-depth Branch MPF.
mkChunkedMpfBundle ::
  Word8 ->
  ByteString ->
  ByteString ->
  ByteString ->
  [ByteString] ->
  ([TxInInfo], Tx -> [Data], Tx -> (ScriptPurpose, Data), Tx -> ScriptRun)
mkChunkedMpfBundle refTag phasRoot keyBytes valBytes neighs64 =
  let chunks = mkBranch64StepChunks neighs64
      chunkRefs = [refAt refTag i | i <- [0 .. 3 :: Integer]]
      chunkIns = [dataRefIn refTag i ch | (i, ch) <- zip [0 ..] chunks]
      mpfIdxs tx = [I (refIdxOf tx r) | r <- chunkRefs]
      claim tx = Constr 0 [Constr 0 [], B phasRoot, B keyBytes, B (blake256 valBytes), List (mpfIdxs tx)]
      redPair tx = (Rewarding chunkVerifyCred, claim tx)
      run tx = ScriptRun "mpf_chunked_verify.verify.withdraw" [] (rewardingContext tx chunkVerifyCred)
   in (chunkIns, mpfIdxs, redPair, run)

-- =============================================================================
-- #42: unused_script_witness (Dir A + Dir B on 32 KB script_witnesses)
-- =============================================================================

unusedScriptWitnessMatrix :: TestTree
unusedScriptWitnessMatrix =
  testGroup
    "#42 unused_script_witness"
    [ runMatrixCase "unused_script_witness" "DirA" "witness_grammar: 32 KB script_witnesses (16 x 2 KB Tier-3, budget=16)" txGram runsGram
    , runMatrixCase "unused_script_witness" "DirA" "witness_scan: 32 KB script_witnesses hashing 16 KB PlutusV3 at index 15 (Tier-3)" txScan runsScan
    , runMatrixCase "unused_script_witness" "DirA" "terminal: accepted unused 16 KB witness + depth-64 source_index (+ mints)" txTermA runsTermA
    , runMatrixCase "unused_script_witness" "DirB" "terminal: forced UnusedScriptWitness(15) refuted + depth-64 source_index (+ mints)" txTermB runsTermB
    ]
  where
    cat4 = [0x00, 0x00, 0x00, 0x3a]
    tName = BS.pack cat4 <> SF.hash28 0x42
    preRoot = bytes 32 0x44
    witScanHash = SF.hash28 0x64
    termHash = SF.terminalHash

    -- 1. witness_grammar on 16 x 2,000 B PlutusV3 scripts (~32,160 B Tier-3)
    wits16x2k = [versionedScriptItem 3 (bytes 1_990 (fromIntegral i)) | i <- [1 .. 16 :: Int]]
    tfG = SF.mkTxFixture SF.baseBody {SF.bScriptWits = wits16x2k}
    (refsG, mkCarrG) = mkTier3Field tfG 6
    bG = boundV1D (SF.acceptedSubject tfG.tfTxId) tfG.tfCompactNormal False preRoot
    resG = Constr 0 [bG, sourceIndexD preRoot 16, factsD 1 (some (B (SF.hash28 0x99))) False]
    gCp0 = grammarCpAt tfG.tfTxId 6 wits16x2k 0
    wCp0G = walkCpAt tfG.tfTxId 6 wits16x2k 0
    stGIn = Constr 0 [resG, I 15, cursorD bG 6 0 (grammarDigest gCp0), none, SF.boolD False]
    stGOut = Constr 0 [resG, I 15, cursorD bG 6 1 (walkDigest wCp0G), none, SF.boolD False]
    (txGram, runsGram) =
      stepRun
        tName
        refsG
        stGIn
        witScanHash
        stGOut
        "fraud_proofs/unused_script_witness/witness_grammar.main.spend"
        [B witScanHash, B (SF.symbolBytes SF.threadCs), B fpH]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress witScanHash) tx), SF.witnessOpening tfG.tfCompactNormal tfG.tfWitnessSetData (mkCarrG tx), B gCp0, I 16]])

    -- 2. witness_scan on 15 x 1,000 B + 1 x 16,000 B PlutusV3 at index 15 (~31,200 B Tier-3)
    bigBody16k = bytes 16_000 0xab
    bigWit16k = versionedScriptItem 3 bigBody16k
    bigHash16k = versionedScriptHash 3 bigBody16k
    witsScan = [versionedScriptItem 3 (bytes 990 (fromIntegral i)) | i <- [1 .. 15 :: Int]] <> [bigWit16k]
    tfS = SF.mkTxFixture SF.baseBody {SF.bScriptWits = witsScan}
    (refsS, mkCarrS) = mkTier3Field tfS 6
    bS = boundV1D (SF.acceptedSubject tfS.tfTxId) tfS.tfCompactNormal False preRoot
    resS = Constr 0 [bS, sourceIndexD preRoot 16, factsD 1 (some (B bigHash16k)) False]
    wCp0S = walkCpAt tfS.tfTxId 6 witsScan 0
    wCp16S = walkCpAt tfS.tfTxId 6 witsScan 16
    stSIn = Constr 0 [resS, I 15, cursorD bS 6 1 (walkDigest wCp0S), none, SF.boolD False]
    stSOut = Constr 0 [resS, I 15, cursorD bS 6 1 (walkDigest wCp16S), some (B bigHash16k), SF.boolD True]
    (txScan, runsScan) =
      stepRun
        tName
        refsS
        stSIn
        termHash
        stSOut
        "fraud_proofs/unused_script_witness/witness_scan.main.spend"
        [B termHash, B (SF.symbolBytes SF.threadCs), B fpH]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress termHash) tx), SF.witnessOpening tfS.tfCompactNormal tfS.tfWitnessSetData (mkCarrS tx), B wCp0S, I 16]])

    -- 3 & 4. terminal (Dir A + Dir B) with 64-depth Branch MPF on source_index
    srcWit15 = sourceV1D 6 15 "\x0f" 3 bigHash16k (toInteger (BS.length bigWit16k)) preRoot
    n64 = mkBranch64Neighbors 0x42
    root64 = mkBranch64Root bigHash16k (serialise srcWit15) n64
    sel64 = some (Constr 0 [srcWit15, List (mkBranchSteps n64)])
    termParams = [B (SF.symbolBytes roles.proofPolicy), toData roles.proofAddress, B (SF.symbolBytes roles.threadPolicy)]
    mkTermState subj reached =
      let b = boundV1D subj tfS.tfCompactNormal False preRoot
          res = Constr 0 [b, sourceIndexD root64 16, factsD 1 (some (B bigHash16k)) reached]
       in Constr 0 [res, I 15, cursorD b 6 1 (bytes 32 0xbb), some (B bigHash16k), SF.boolD True]
    stTermA = mkTermState (SF.acceptedSubject tfS.tfTxId) False
    forcedKeyB = serialise (Constr 0 [I 1, I 0])
    stTermB = mkTermState (SF.forcedSubject tfS.tfTxId forcedKeyB (Just (Constr unusedScriptWitnessReasonTag [I 15]))) True
    mkTermRed tx =
      Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf roles.proofAddress tx), I (redIdxOf tx (Minting roles.proofPolicy)), sel64]]
    (txTermA, runsTermA) =
      finalizeRun tName stTermA [] [] [] "fraud_proofs/unused_script_witness/terminal.main.spend" termParams mkTermRed []
    (txTermB, runsTermB) =
      finalizeRun tName stTermB [] [] [] "fraud_proofs/unused_script_witness/terminal.main.spend" termParams mkTermRed []

-- =============================================================================
-- #43: receive_purpose_language (Dir A + Dir B on 16 KB script / 32 KB redeemers)
-- =============================================================================

receivePurposeLanguageMatrix :: TestTree
receivePurposeLanguageMatrix =
  testGroup
    "#43 receive_purpose_language"
    [ runMatrixCase "receive_purpose_language" "DirA" "lookup (LookupScan): 32 KB redeemers Tier-3 + depth-64 source_index (PlutusV3)" txLookA runsLookA
    , runMatrixCase "receive_purpose_language" "DirB" "lookup (LookupScan): forced ReceiveForbidden + 32 KB redeemers Tier-3 + depth-64 MPF" txLookB runsLookB
    , runMatrixCase "receive_purpose_language" "DirA" "terminal: accepted PlutusV3 receive RedeemerPresent (+ mints)" txTermA runsTermA
    , runMatrixCase "receive_purpose_language" "DirB" "terminal: forced ReceiveForbidden refuted by Native source (+ mints)" txTermB runsTermB
    ]
  where
    cat4 = [0x00, 0x00, 0x00, 0x3a]
    tName = BS.pack cat4 <> SF.hash28 0x43
    rootA = bytes 32 0x44
    shA = SF.hash28 0x33
    c30 = coordD 3 0
    srcV3 = sourceV1D 6 0 "\x00" 3 shA 16_008 rootA
    srcNat = sourceV1D 6 0 "\x00" 0 shA 16_008 rootA
    n64 = mkBranch64Neighbors 0x43
    idxRoot64 = mkBranch64Root shA (serialise srcV3) n64
    idx64 = sourceIndexD idxRoot64 16

    -- 32 KB redeemers field 8 (2 x 16 KB redeemer items, Tier-3)
    bigRedItem i = "\x84\x03" <> cborUint i <> cborBytes (bytes 15_900 (fromIntegral (i + 1))) <> "\x82\x01\x02"
    reds32k = [bigRedItem 0, bigRedItem 1]
    tfR = SF.mkTxFixture SF.baseBody {SF.bRedeemers = reds32k}
    (refsR, mkCarrR) = mkTier3Field tfR 8
    g8Cp0 = grammarCpAt tfR.tfTxId 8 reds32k 0
    g8Dig = grammarDigest g8Cp0
    lookParams = [B SF.terminalHash, B SF.scanHash, B (SF.symbolBytes SF.threadCs), B SF.fpPolicy]

    mkLookCase subj compact =
      let b = boundV1D subj compact False rootA
          sel = Constr 0 [b, idx64, c30, some (purposeV1D c30 shA shA)]
          ctx = Constr 0 [boundIndexD b idx64, none, Constr 0 []]
          auth = Constr 0 [sel, some srcV3]
          ptrSt = Constr 0 [cursorD b 8 0 g8Dig, c30, SF.boolD False, SF.boolD False]
          outSt = Constr 0 [ctx, Constr 0 [auth, ptrSt]]
       in stepRun
            tName
            refsR
            sel
            SF.scanHash
            outSt
            "fraud_proofs/receive_purpose_language/lookup.main.spend"
            lookParams
            (\tx -> Constr 1 [Constr 2 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.scanHash) tx), some srcV3, List (mkBranchSteps n64), SF.witnessOpening compact tfR.tfWitnessSetData (mkCarrR tx)]])

    (txLookA, runsLookA) = mkLookCase (SF.acceptedSubject tfR.tfTxId) tfR.tfCompactNormal
    (txLookB, runsLookB) =
      mkLookCase
        (SF.forcedSubject tfR.tfTxId "\x00" (Just (Constr receivePurposePlutusV3ForbiddenReasonTag [I 3, I 0])))
        tfR.tfCompactForced

    -- Terminals (Dir A + Dir B)
    termParams = [B (SF.symbolBytes roles.proofPolicy), toData roles.proofAddress, B (SF.symbolBytes roles.threadPolicy)]
    mkFinal subj claim =
      let b = boundV1D subj "" False rootA
          ctx = Constr 0 [boundIndexD b idx64, none, Constr 0 []]
       in Constr 0 [ctx, claim]
    mkAuth srcOpt =
      let b = boundV1D (SF.acceptedSubject rootA) "" False rootA
       in Constr 0 [Constr 0 [b, idx64, c30, some (purposeV1D c30 shA shA)], srcOpt]
    stTermA = mkFinal (SF.acceptedSubject rootA) (Constr 5 [Constr 0 [mkAuth (some srcV3), SF.boolD False]])
    stTermB = mkFinal (SF.forcedSubject rootA "\x00" (Just (Constr receivePurposePlutusV3ForbiddenReasonTag [I 3, I 0]))) (Constr 4 [mkAuth (some srcNat)])
    mkTermRed tx =
      Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf roles.proofAddress tx), I (redIdxOf tx (Minting roles.proofPolicy))]]
    (txTermA, runsTermA) = finalizeRun tName stTermA [] [] [] "fraud_proofs/receive_purpose_language/terminal.main.spend" termParams mkTermRed []
    (txTermB, runsTermB) = finalizeRun tName stTermB [] [] [] "fraud_proofs/receive_purpose_language/terminal.main.spend" termParams mkTermRed []

-- =============================================================================
-- #44: direct_script_derivation (819 inputs / 1,092 observers / 908 mint / 64-depth MPF)
-- =============================================================================

directScriptDerivationMatrix :: TestTree
directScriptDerivationMatrix =
  testGroup
    "#44 direct_script_derivation"
    [ runMatrixCase "direct_script_derivation" "DirA" "step_01 (AcceptedSource): 64-depth Branch MPF via mpf_chunked_verify (+ verifier)" txS1A runsS1A
    , runMatrixCase "direct_script_derivation" "DirB" "step_01 (ForcedSource): 64-depth Branch MPF inline on forced_transactions_root" txS1B runsS1B
    , runMatrixCase "direct_script_derivation" "DirA" "bind_pre_state: 64-depth Branch MPF on transition_trace_root (+ verifier)" txBindPre runsBindPre
    , runMatrixCase "direct_script_derivation" "DirA" "source_resolved: 819 spend inputs Tier-3 (batch 16 at tail 803..818)" txSrcRes runsSrcRes
    , runMatrixCase "direct_script_derivation" "DirA" "source_authenticate: budget=1 with 64-depth Branch MPF on event_pre_root" txSrcAuth runsSrcAuth
    , runMatrixCase "direct_script_derivation" "DirA" "source_grammar: 32 KB script_witnesses Tier-3 (16 x 2 KB, batch 16)" txSrcGram runsSrcGram
    , runMatrixCase "direct_script_derivation" "DirA" "source_finish: 32 KB script_witnesses Tier-3 exhaustion" txSrcFin runsSrcFin
    , runMatrixCase "direct_script_derivation" "DirA" "spend_scan: 819 spend inputs Tier-3 (batch 16 at tail 803..818)" txSpdScan runsSpdScan
    , runMatrixCase "direct_script_derivation" "DirA" "all_purposes_spend: 819 spend inputs Tier-3 (take 1 at index 818)" txApSpd runsApSpd
    , runMatrixCase "direct_script_derivation" "DirA" "all_purposes_spend_resolve: 64-depth event_pre_root + 16-depth source_index MPF" txApSpdRes runsApSpdRes
    , runMatrixCase "direct_script_derivation" "DirA" "all_purposes_observe: 1,092 observers Tier-3 + 64-depth source_index MPF" txApObs runsApObs
    , runMatrixCase "direct_script_derivation" "DirA" "all_purposes_mint: 908 mint policies Tier-3 + 64-depth source_index MPF" txApMint runsApMint
    , runMatrixCase "direct_script_derivation" "DirB" "claim_adjudicate (LookupScan): 32 KB redeemers Tier-3 + 64-depth source_index MPF" txAdj runsAdj
    , runMatrixCase "direct_script_derivation" "DirA" "claim_terminal: accepted observed fault (+ mints)" txTermA runsTermA
    , runMatrixCase "direct_script_derivation" "DirB" "claim_terminal: forced ScriptSourceMissing refuted (+ mints)" txTermB runsTermB
    ]
  where
    cat4 = [0x00, 0x00, 0x00, 0x3f]
    tNameBase = BS.pack cat4 <> SF.hash28 0x44
    preRootA = bytes 32 0xaa
    postRootA = bytes 32 0xbb
    authHash = SF.hash28 0x52
    mapHash = SF.hash28 0x53
    witScanHash = SF.hash28 0x56
    resolveHash = SF.hash28 0x61
    mintGramHash = SF.hash28 0x62
    obsOpenHash = SF.hash28 0x64
    recGramHash = SF.hash28 0x66
    lookupHash = SF.hash28 0x71
    claimedGramHash = SF.hash28 0x72
    shV3 = SF.hash28 0x22
    srcV3 = sourceV1D 6 0 "\x00" 3 shV3 16_008 preRootA

    -- 1. step_01 AcceptedSource (64-depth Branch MPF + mpf_chunked_verify)
    tfBase = SF.mkTxFixture SF.baseBody
    nS1A = mkBranch64Neighbors 0x44
    txPhas64 = mkBranch64Root tfBase.tfTxId tfBase.tfNormalSource nS1A
    hdrS1A = SF.headerDataFor txPhas64 1 SF.emptyRoot 0 1_500 44 155_381
    tNameS1A = SF.threadNameFor cat4 hdrS1A
    outS1A = Constr 0 [SF.acceptedSubject tfBase.tfTxId, hdrS1A, B tfBase.tfCompactNormal]
    (mpfRefsS1A, mpfIdxsS1A, mpfRedS1A, mpfRunS1A) = mkChunkedMpfBundle 0x70 txPhas64 tfBase.tfTxId tfBase.tfNormalSource nS1A
    txS1A0 =
      emptyTx
        { inputs = [SF.threadIn tNameS1A (stepDatum none)]
        , referenceInputs = [hubRefInStd SF.hubHash SF.sqHash, blockRefInStd SF.sqHash hdrS1A] <> mpfRefsS1A
        , outputs = [SF.nextOut SF.nextHash tNameS1A (stepDatum (some outS1A))]
        , signatories = [prover]
        , withdrawals = [(chunkVerifyCred, 0)]
        }
    redS1A =
      let incl =
            Constr
              1
              [ Constr
                  0
                  [ I (ownInIdx txS1A0)
                  , I (outIdxOf (SF.scriptAddress SF.nextHash) txS1A0)
                  , I (refIdxOf txS1A0 SF.hubRef)
                  , I (refIdxOf txS1A0 SF.blockRef)
                  , B tfBase.tfTxId
                  , B tfBase.tfNormalSource
                  , B txPhas64
                  , List (mpfIdxsS1A txS1A0)
                  ]
              ]
       in Constr 1 [Constr 0 [Constr 0 [incl]]]
    txS1A = txS1A0 {redeemers = [(Spending ownRef, redS1A), mpfRedS1A txS1A0]}
    runsS1A =
      [ ScriptRun "fraud_proofs/direct_script_derivation/step_01.main.spend" (SF.step1Params SF.threadCs) (spendingContext txS1A ownRef)
      , mpfRunS1A txS1A
      ]

    -- 2. step_01 ForcedSource (64-depth Branch MPF inline)
    fKey = Constr 0 [B (bytes 32 0x74), I 17]
    fLeaf = SF.forcedLeaf tfBase (Just (Constr 31 [I 0, I 0]))
    nS1B = mkBranch64Neighbors 0x45
    fPhas64 = mkBranch64Root (serialise fKey) (serialise fLeaf) nS1B
    fMem64 = Constr 0 [B fPhas64, fKey, fLeaf, List (mkBranchSteps nS1B)]
    hdrS1B = SF.headerDataFor SF.emptyRoot 0 fPhas64 1 1_500 44 155_381
    tNameS1B = SF.threadNameFor cat4 hdrS1B
    outS1B = Constr 0 [SF.forcedSubject tfBase.tfTxId (serialise fKey) (Just (Constr 31 [I 0, I 0])), hdrS1B, B tfBase.tfCompactForced]
    txS1B0 =
      emptyTx
        { inputs = [SF.threadIn tNameS1B (stepDatum none)]
        , outputs = [SF.nextOut SF.nextHash tNameS1B (stepDatum (some outS1B))]
        , signatories = [prover]
        }
    redS1B = Constr 1 [Constr 0 [SF.forcedSourceArg (ownInIdx txS1B0) (outIdxOf (SF.scriptAddress SF.nextHash) txS1B0) hdrS1B fMem64]]
    txS1B = txS1B0 {redeemers = [(Spending ownRef, redS1B)]}
    runsS1B = [ScriptRun "fraud_proofs/direct_script_derivation/step_01.main.spend" (SF.step1Params SF.threadCs) (spendingContext txS1B ownRef)]

    -- 3. bind_pre_state (64-depth Branch MPF on transition_trace_root + mpf_chunked_verify)
    evKeyL2 = Constr 2 [B tfBase.tfTxId]
    trStep0 = Constr 0 [I 1, I 0, evKeyL2, Constr 2 [], B preRootA, B postRootA, I 0, I 0]
    nBp = mkBranch64Neighbors 0x46
    trPhas64 = mkBranch64Root (serialise (I 0)) (serialise trStep0) nBp
    hdrBp =
      Constr
        0
        [ B (bytes 32 0x90)
        , B SF.emptyRoot
        , B SF.emptyRoot
        , B SF.emptyRoot
        , B (SF.countedRoot 2 preRootA 1)
        , B SF.emptyRoot
        , B (SF.countedRoot 4 trPhas64 1)
        , B SF.emptyRoot
        , B SF.emptyRoot
        , I 0, I 0, I 1, I 0, I 1, I 1, I 0
        , I 1_000, I 2_000, I 10, I 0, I 44, I 155_381, I 0
        , B (SF.hash28 0x00), B (SF.hash28 0x01), I 1
        ]
    tNameBp = SF.threadNameFor cat4 hdrBp
    stBpIn = Constr 0 [SF.acceptedSubject tfBase.tfTxId, hdrBp, B tfBase.tfCompactNormal, I 0]
    stBpOut = boundV1D (SF.acceptedSubject tfBase.tfTxId) tfBase.tfCompactNormal False preRootA
    (mpfRefsBp, mpfIdxsBp, mpfRedBp, mpfRunBp) = mkChunkedMpfBundle 0x71 trPhas64 (serialise (I 0)) (serialise trStep0) nBp
    txBp0 =
      emptyTx
        { inputs = [SF.threadIn tNameBp (stepDatum (some stBpIn))]
        , referenceInputs = mpfRefsBp
        , outputs = [SF.nextOut SF.nextHash tNameBp (stepDatum (some stBpOut))]
        , signatories = [prover]
        , withdrawals = [(chunkVerifyCred, 0)]
        }
    memBp = Constr 0 [B trPhas64, I 0, trStep0, Constr 1 [Constr 0 [List (mpfIdxsBp txBp0)]]]
    redBp = Constr 1 [Constr 0 [I (ownInIdx txBp0), I (outIdxOf (SF.scriptAddress SF.nextHash) txBp0), memBp]]
    txBindPre = txBp0 {redeemers = [(Spending ownRef, redBp), mpfRedBp txBp0]}
    runsBindPre =
      [ ScriptRun "fraud_proofs/direct_script_derivation/bind_pre_state.main.spend" [B SF.nextHash, B (SF.symbolBytes SF.threadCs)] (spendingContext txBindPre ownRef)
      , mpfRunBp txBindPre
      ]

    -- Shared 819-input fixture
    tf819 = SF.mkTxFixture SF.baseBody {SF.bInputs = maxSpendInputs819}
    (refs819, mkCarr819) = mkTier3Field tf819 0
    b819 = boundV1D (SF.acceptedSubject tf819.tfTxId) tf819.tfCompactNormal False preRootA
    idxEmpty = sourceIndexD SF.emptyRoot 0
    cp819_803 = walkCpAt tf819.tfTxId 0 maxSpendInputs819 803
    cp819_818 = walkCpAt tf819.tfTxId 0 maxSpendInputs819 818
    cp819_819 = walkCpAt tf819.tfTxId 0 maxSpendInputs819 819

    -- 4. source_resolved (819 spend inputs Tier-3, batch 16 at tail 803..818)
    stSrIn = Constr 0 [cursorD b819 0 1 (walkDigest cp819_803), idxEmpty, SF.boolD False]
    stSrAdv = Constr 0 [cursorD b819 0 1 (walkDigest cp819_819), idxEmpty, SF.boolD True]
    stSrOut = Constr 0 [B SF.ownScript, Constr 0 [stSrAdv, I 803, List (B <$> drop 803 maxSpendInputs819)]]
    (txSrcRes, runsSrcRes) =
      stepRun
        tNameBase
        refs819
        stSrIn
        authHash
        stSrOut
        "fraud_proofs/direct_script_derivation/source_resolved.main.spend"
        [B authHash, B (SF.hash28 0x54), B (SF.symbolBytes SF.threadCs), B SF.fpPolicy]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress authHash) tx), SF.bodyOpening tf819.tfCompactNormal (mkCarr819 tx), B cp819_803, I 16]])

    -- 5. source_authenticate (budget=1 with 64-depth Branch MPF on event_pre_root)
    inpTail = maxSpendInputs819 !! 818
    tailOutIdx = (818 :: Integer) `mod` 64
    descRefScript = descriptorCbor tailOutIdx ("\x60" <> SF.hash28 0x11) 5_000_000 3 shV3 []
    nSa = mkBranch64Neighbors 0x47
    preRootSa = mkBranch64Root inpTail descRefScript nSa
    bSa = boundV1D (SF.acceptedSubject tf819.tfTxId) tf819.tfCompactNormal False preRootSa
    advSa = Constr 0 [cursorD bSa 0 1 (walkDigest cp819_819), idxEmpty, SF.boolD True]
    stSaIn = Constr 0 [B (SF.hash28 0x51), Constr 0 [advSa, I 818, List [B inpTail]]]
    srcCandSa = sourceV1D 0 818 inpTail 3 shV3 4 (bytes 32 0x44)
    stSaOut = Constr 0 [B (SF.hash28 0x51), Constr 0 [advSa, List [some srcCandSa]]]
    (txSrcAuth, runsSrcAuth) =
      stepRun
        tNameBase
        []
        stSaIn
        mapHash
        stSaOut
        "fraud_proofs/direct_script_derivation/source_authenticate.main.spend"
        [B mapHash, B (SF.symbolBytes SF.threadCs)]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress mapHash) tx), List [Constr 0 [B descRefScript, List (mkBranchSteps nSa)]]]])

    -- 6 & 7. source_grammar + source_finish (32 KB script_witnesses Tier-3)
    wits32k = [versionedScriptItem 3 (bytes 1_990 (fromIntegral i)) | i <- [1 .. 16 :: Int]]
    tfW32 = SF.mkTxFixture SF.baseBody {SF.bScriptWits = wits32k}
    (refsW32, mkCarrW32) = mkTier3Field tfW32 6
    bW32 = boundV1D (SF.acceptedSubject tfW32.tfTxId) tfW32.tfCompactNormal False preRootA
    gCpW0 = grammarCpAt tfW32.tfTxId 6 wits32k 0
    wCpW0 = walkCpAt tfW32.tfTxId 6 wits32k 0
    wCpW16 = walkCpAt tfW32.tfTxId 6 wits32k 16
    stSgIn = Constr 0 [cursorD bW32 6 0 (grammarDigest gCpW0), idxEmpty, SF.boolD False]
    stSgOut = Constr 0 [cursorD bW32 6 1 (walkDigest wCpW0), idxEmpty, SF.boolD False]
    (txSrcGram, runsSrcGram) =
      stepRun
        tNameBase
        refsW32
        stSgIn
        witScanHash
        stSgOut
        "fraud_proofs/direct_script_derivation/source_grammar.main.spend"
        [B witScanHash, B (SF.symbolBytes SF.threadCs), B SF.fpPolicy]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress witScanHash) tx), SF.witnessOpening tfW32.tfCompactNormal tfW32.tfWitnessSetData (mkCarrW32 tx), B gCpW0, I 16]])
    stSfIn = Constr 0 [cursorD bW32 6 1 (walkDigest wCpW16), idxEmpty, SF.boolD True]
    stSfOut = boundIndexD bW32 idxEmpty
    (txSrcFin, runsSrcFin) =
      stepRun
        tNameBase
        refsW32
        stSfIn
        SF.nextHash
        stSfOut
        "fraud_proofs/direct_script_derivation/source_finish.main.spend"
        [B SF.nextHash, B (SF.symbolBytes SF.threadCs), B SF.fpPolicy]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.nextHash) tx), SF.witnessOpening tfW32.tfCompactNormal tfW32.tfWitnessSetData (mkCarrW32 tx), B wCpW16]])

    -- 8. spend_scan (819 spend inputs Tier-3, batch 16 at tail 803..818)
    targCand = Constr 0 [B shV3, B inpTail]
    -- All items 803..817 < inpTail (since txId increases with index) -> rank increases by 15!
    stSpdIn = Constr 0 [idxEmpty, cursorD b819 0 1 (walkDigest cp819_803), I 818, targCand, I 803, SF.boolD False]
    stSpdOut = Constr 0 [idxEmpty, cursorD b819 0 1 (walkDigest cp819_819), I 818, targCand, I 818, SF.boolD True]
    (txSpdScan, runsSpdScan) =
      stepRun
        tNameBase
        refs819
        stSpdIn
        SF.ownScript
        stSpdOut
        "fraud_proofs/direct_script_derivation/spend_scan.main.spend"
        [B lookupHash, B (SF.symbolBytes SF.threadCs), B SF.fpPolicy]
        (\tx -> Constr 1 [Constr 0 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.ownScript) tx), SF.bodyOpening tf819.tfCompactNormal (mkCarr819 tx), B cp819_803, I 16]]])

    -- 9. all_purposes_spend (819 spend inputs Tier-3, take 1 at index 818)
    nIdx16 = mkBranchKNeighbors 16 0x48
    idxRoot16 = mkBranchKRoot shV3 (serialise srcV3) nIdx16
    idx16 = sourceIndexD idxRoot16 16
    stApSpdIn = Constr 0 [cursorD b819 0 1 (walkDigest cp819_818), idx16, factsD 0 none False, SF.boolD False]
    stApSpdAdv = Constr 0 [cursorD b819 0 1 (walkDigest cp819_819), idx16, factsD 0 none False, SF.boolD True]
    stApSpdOut = Constr 0 [B SF.ownScript, stApSpdAdv, List [B inpTail]]
    (txApSpd, runsApSpd) =
      stepRun
        tNameBase
        refs819
        stApSpdIn
        resolveHash
        stApSpdOut
        "fraud_proofs/direct_script_derivation/all_purposes_spend.main.spend"
        [B resolveHash, B (SF.symbolBytes SF.threadCs), B SF.fpPolicy]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress resolveHash) tx), SF.bodyOpening tf819.tfCompactNormal (mkCarr819 tx), B cp819_818, I 1]])

    -- 10. all_purposes_spend_resolve (64-depth event_pre_root + 16-depth source_index MPF)
    descScriptV3 = descriptorCbor tailOutIdx ("\x70" <> shV3) 5_000_000 (-1) "" []
    nPre64 = mkBranch64Neighbors 0x49
    preRootV3 = mkBranch64Root inpTail descScriptV3 nPre64
    bRes = boundV1D (SF.acceptedSubject tf819.tfTxId) tf819.tfCompactNormal False preRootV3
    stResWalkIn = Constr 0 [cursorD bRes 0 1 (walkDigest cp819_819), idx16, factsD 0 (some (B shV3)) False, SF.boolD True]
    stResIn = Constr 0 [B (SF.hash28 0x69), stResWalkIn, List [B inpTail]]
    stResOut = Constr 0 [cursorD bRes 0 1 (walkDigest cp819_819), idx16, factsD 1 (some (B shV3)) True, SF.boolD True]
    wSpend64 = Constr 0 [B descScriptV3, List (mkBranchSteps nPre64), some (Constr 0 [srcV3, List (mkBranchSteps nIdx16)])]
    (txApSpdRes, runsApSpdRes) =
      stepRun
        tNameBase
        []
        stResIn
        mintGramHash
        stResOut
        "fraud_proofs/direct_script_derivation/all_purposes_spend_resolve.main.spend"
        [B mintGramHash, B (SF.symbolBytes SF.threadCs)]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress mintGramHash) tx), List [wSpend64]]])

    -- 11. all_purposes_observe (1,092 observers Tier-3 + 64-depth source_index MPF)
    tfObs = SF.mkTxFixture SF.baseBody {SF.bObservers = maxObservers1092}
    (refsObs, mkCarrObs) = mkTier3Field tfObs 3
    obsLast = maxObservers1092 !! 1091
    srcObsV3 = sourceV1D 6 0 "\x00" 3 obsLast 16_008 preRootA
    nObs64 = mkBranch64Neighbors 0x4a
    idxObsRoot64 = mkBranch64Root obsLast (serialise srcObsV3) nObs64
    idxObs64 = sourceIndexD idxObsRoot64 16
    bObs = boundV1D (SF.acceptedSubject tfObs.tfTxId) tfObs.tfCompactNormal False preRootA
    cpObs1091 = walkCpAt tfObs.tfTxId 3 maxObservers1092 1091
    cpObs1092 = walkCpAt tfObs.tfTxId 3 maxObservers1092 1092
    stObsIn = Constr 0 [cursorD bObs 3 1 (walkDigest cpObs1091), idxObs64, factsD 0 (some (B obsLast)) False, SF.boolD False]
    stObsOut = Constr 0 [cursorD bObs 3 1 (walkDigest cpObs1092), idxObs64, factsD 1 (some (B obsLast)) True, SF.boolD True]
    wObs64 = Constr 0 [srcObsV3, List (mkBranchSteps nObs64)]
    (txApObs, runsApObs) =
      stepRun
        tNameBase
        refsObs
        stObsIn
        recGramHash
        stObsOut
        "fraud_proofs/direct_script_derivation/all_purposes_observe.main.spend"
        [B recGramHash, B (SF.symbolBytes SF.threadCs), B SF.fpPolicy]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress recGramHash) tx), SF.bodyOpening tfObs.tfCompactNormal (mkCarrObs tx), B cpObs1091, List [wObs64]]])

    -- 12. all_purposes_mint (908 mint policies Tier-3 + 64-depth source_index MPF)
    (mintPols908, mintItems908) = maxMintPolicies908
    tfMint = SF.mkTxFixture SF.baseBody {SF.bMint = mintItems908}
    (refsMint, mkCarrMint) = mkTier3Field tfMint 5
    polLast = mintPols908 !! 907
    srcMintV3 = sourceV1D 6 0 "\x00" 3 polLast 16_008 preRootA
    nMint64 = mkBranch64Neighbors 0x4b
    idxMintRoot64 = mkBranch64Root polLast (serialise srcMintV3) nMint64
    idxMint64 = sourceIndexD idxMintRoot64 16
    bMint = boundV1D (SF.acceptedSubject tfMint.tfTxId) tfMint.tfCompactNormal False preRootA
    cpMint907 = walkCpAt tfMint.tfTxId 5 mintItems908 907
    cpMint908 = walkCpAt tfMint.tfTxId 5 mintItems908 908
    stMintIn = Constr 0 [cursorD bMint 5 1 (walkDigest cpMint907), idxMint64, factsD 0 (some (B polLast)) False, SF.boolD False]
    stMintOut = Constr 0 [cursorD bMint 5 1 (walkDigest cpMint908), idxMint64, factsD 1 (some (B polLast)) True, SF.boolD True]
    wMint64 = Constr 0 [srcMintV3, List (mkBranchSteps nMint64)]
    (txApMint, runsApMint) =
      stepRun
        tNameBase
        refsMint
        stMintIn
        obsOpenHash
        stMintOut
        "fraud_proofs/direct_script_derivation/all_purposes_mint.main.spend"
        [B obsOpenHash, B (SF.symbolBytes SF.threadCs), B SF.fpPolicy]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress obsOpenHash) tx), SF.bodyOpening tfMint.tfCompactNormal (mkCarrMint tx), B cpMint907, List [wMint64]]])

    -- 13. claim_adjudicate (LookupScan on 32 KB redeemers Tier-3 + 64-depth source_index MPF)
    bigRed i = "\x84\x00" <> cborUint i <> cborBytes (bytes 15_900 (fromIntegral (i + 3))) <> "\x82\x01\x02"
    redsAdj = [bigRed 0, bigRed 1]
    tfAdj = SF.mkTxFixture SF.baseBody {SF.bRedeemers = redsAdj}
    (refsAdj, mkCarrAdj) = mkTier3Field tfAdj 8
    nAdj64 = mkBranch64Neighbors 0x4c
    idxAdjRoot64 = mkBranch64Root shV3 (serialise srcV3) nAdj64
    idxAdj64 = sourceIndexD idxAdjRoot64 16
    bAdj = boundV1D (SF.forcedSubject tfAdj.tfTxId "" (Just (Constr 32 [I 0, I 0]))) tfAdj.tfCompactForced False preRootA
    c00 = coordD 0 0
    purpAdj = purposeV1D c00 shV3 shV3
    ctxAdj = Constr 0 [boundIndexD bAdj idxAdj64, none, Constr 0 []]
    stAdjIn = Constr 0 [ctxAdj, Constr 2 [purpAdj]]
    authAdj = Constr 0 [Constr 0 [bAdj, idxAdj64, c00, some purpAdj], some srcV3]
    gAdj0 = grammarDigest (grammarCpAt tfAdj.tfTxId 8 redsAdj 0)
    stAdjOut = Constr 0 [ctxAdj, Constr 0 [authAdj, Constr 0 [cursorD bAdj 8 0 gAdj0, c00, SF.boolD False, SF.boolD False]]]
    (txAdj, runsAdj) =
      stepRun
        tNameBase
        refsAdj
        stAdjIn
        claimedGramHash
        stAdjOut
        "fraud_proofs/direct_script_derivation/claim_adjudicate.main.spend"
        [B SF.terminalHash, B claimedGramHash, B (SF.symbolBytes SF.threadCs), B SF.fpPolicy]
        (\tx -> Constr 1 [Constr 2 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress claimedGramHash) tx), some srcV3, List (mkBranchSteps nAdj64), SF.witnessOpening tfAdj.tfCompactForced tfAdj.tfWitnessSetData (mkCarrAdj tx)]])

    -- 14 & 15. claim_terminal (Dir A + Dir B + mints)
    termParams = [B (SF.symbolBytes roles.proofPolicy), toData roles.proofAddress, B (SF.symbolBytes roles.threadPolicy)]
    tNameTerm = BS.pack [0, 0, 0, 0x2d] <> SF.hash28 0x44
    bTermA = boundV1D (SF.acceptedSubject preRootA) (bytes 200 0x84) False preRootA
    obsNoSrc = some (Constr 0 [Constr 0 [Constr 0 [bTermA, idxAdj64, coordD 2 0, some (purposeV1D (coordD 2 0) shV3 shV3)], none], SF.boolD False])
    stTermA = Constr 0 [Constr 0 [boundIndexD bTermA idxAdj64, obsNoSrc, Constr 0 []], Constr 0 []]
    bTermB = boundV1D (SF.forcedSubject preRootA (bytes 39 0xcd) (Just (Constr 31 [I 2, I 0]))) (bytes 200 0x84) False preRootA
    stTermB = Constr 0 [Constr 0 [boundIndexD bTermB idxAdj64, none, Constr 0 []], Constr 4 [Constr 0 [Constr 0 [bTermB, idxAdj64, coordD 2 0, some (purposeV1D (coordD 2 0) shV3 shV3)], some srcV3]]]
    mkTermRed tx = Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf roles.proofAddress tx), I (redIdxOf tx (Minting roles.proofPolicy))]]
    (txTermA, runsTermA) = finalizeRun tNameTerm stTermA [] [] [] "fraud_proofs/direct_script_derivation/claim_terminal.main.spend" termParams mkTermRed []
    (txTermB, runsTermB) = finalizeRun tNameTerm stTermB [] [] [] "fraud_proofs/direct_script_derivation/claim_terminal.main.spend" termParams mkTermRed []

-- =============================================================================
-- #45: mint_authorization (Dir A L2; NOTE: L2-only, no ForcedTxValid path here)
-- =============================================================================

mintAuthorizationMatrix :: TestTree
mintAuthorizationMatrix =
  testGroup
    "#45 mint_authorization"
    [ runMatrixCase "mint_authorization" "DirA" "step_02 (PublishedArgs): 2x 64-depth Branch MPF via SDC + 908-policy 32 KB mint Tier-3" txS2 runsS2
    , runMatrixCase "mint_authorization" "DirA" "step_03 (StartUnsatisfied): 32,768 B native script + 318 addr witnesses (65,525 B / 5 chunks)" txS3 runsS3
    , runMatrixCase "mint_authorization" "DirA" "evaluate (Advance): 16 ops (8 Token + 8 Frame) scanning 318 signers on 65,525 B (5 chunks)" txEval runsEval
    , runMatrixCase "mint_authorization" "DirA" "witness_scan (Advance): 32 KB script_witnesses (3 chunks, batch 16 x 2 KB)" txWScan runsWScan
    , runMatrixCase "mint_authorization" "DirA" "step_04 (ResolveNext): 819 spend inputs Tier-3 (cursor=818) + 64-depth Branch MPF inline" txS4 runsS4
    ]
  where
    cat4 = [0x00, 0x00, 0x00, 0x17]
    priorRoot = bytes 32 0xaa
    evalHash = SF.hash28 0x62
    witScanHash = SF.hash28 0x63
    certPol = SF.fpPolicy

    -- 1. step_02 PublishedArgs: 2x 64-depth Branch MPF via StructuredDataCarriage + 908-policy Tier-3 mint
    (_, mintItems908) = maxMintPolicies908
    tfM = SF.mkTxFixture SF.baseBody {SF.bStart = 10, SF.bEnd = 20, SF.bMint = mintItems908}
    (refsM, mkCarrM) = mkTier3Field tfM 5
    evKeyM = Constr 2 [B tfM.tfTxId]
    evValM = Constr 0 [I 0, Constr 2 []]
    trValM = Constr 0 [I 1, I 0, evKeyM, Constr 2 [], B priorRoot, B (bytes 32 0xbb), I 0, I 0]
    nEvM = mkBranch64Neighbors 0x51
    nTrM = mkBranch64Neighbors 0x52
    evPhasM = mkBranch64Root (serialise evKeyM) (serialise evValM) nEvM
    trPhasM = mkBranch64Root (serialise (I 0)) (serialise trValM) nTrM
    evCountedM = SF.countedRoot eventToStepRootDomain evPhasM 1
    trCountedM = SF.countedRoot transitionTraceRootDomain trPhasM 1
    hdrM =
      Constr
        0
        [ B SF.emptyRoot, B SF.emptyRoot, B SF.emptyRoot, B SF.emptyRoot, B SF.emptyRoot, B SF.emptyRoot
        , B trCountedM, B evCountedM, B SF.emptyRoot
        , I 0, I 0, I 1, I 0, I 1, I 1, I 0
        , I 1_000, I 2_000, I 1_500, I 0, I 0, I 0, I 0
        , B (SF.hash28 0x00), B (SF.hash28 0x01), I 1
        ]
    tNameM = SF.threadNameFor cat4 hdrM
    rHdrM = refAt 0x60 0
    rEvHeadM = refAt 0x60 1
    rEvPrfM = refAt 0x60 2
    rTrHeadM = refAt 0x60 3
    rTrPrfM = refAt 0x60 4
    rTailM = refAt 0x60 5
    sdcRefsM =
      [ dataRefIn 0x60 0 hdrM
      , dataRefIn 0x60 1 (List [Constr eventToStepRootDomain [], B evCountedM, B evPhasM, I 1, evKeyM, evValM])
      , dataRefIn 0x60 2 (List (mkBranchSteps nEvM))
      , dataRefIn 0x60 3 (List [Constr transitionTraceRootDomain [], B trCountedM, B trPhasM, I 1, I 0, trValM])
      , dataRefIn 0x60 4 (List (mkBranchSteps nTrM))
      , dataRefIn 0x60 5 (List [I 907, I directionScriptAbsent])
      ]
    mkPubEvM tx =
      let evT = sdcConstr 0 (sdcListParts [sdcRef (refIdxOf tx rEvHeadM), sdcListItems [sdcRef (refIdxOf tx rEvPrfM)]])
          trT = sdcConstr 0 (sdcListParts [sdcRef (refIdxOf tx rTrHeadM), sdcListItems [sdcRef (refIdxOf tx rTrPrfM)]])
       in sdcStruct (sdcConstr 0 (sdcListParts [sdcListItems [sdcRef (refIdxOf tx rHdrM), evT, trT], sdcRef (refIdxOf tx rTailM)]))
    mintPre908 = fieldOf mintItems908
    -- 908 items -> 3-byte array header (99 03 8c); first batch skips 32 items
    curAfter32 = 3 + sum (toInteger . BS.length . encItem <$> take 32 mintItems908)
    ctrl32 = Constr 0 [I 908, I 32, I curAfter32, I 0, I 0, none, B "", SF.boolD False]
    stS2In = Constr 0 [B tfM.tfTxId, B tfM.tfWitnessSetHash, I 10, I 20]
    stS2Out = Constr 1 [B tfM.tfTxId, B tfM.tfWitnessSetHash, I 10, I 20, B priorRoot, I 907, I directionScriptAbsent, B (blake256 mintPre908), ctrl32]
    (txS2, runsS2) =
      stepRun
        tNameM
        (refsM <> sdcRefsM)
        stS2In
        SF.ownScript
        stS2Out
        "fraud_proofs/mint_authorization/step_02.main.spend"
        [B SF.nextHash, B (SF.symbolBytes SF.threadCs), B certPol]
        (\tx -> Constr 1 [Constr 1 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.ownScript) tx), mkPubEvM tx, SF.bodyOpening tfM.tfCompactNormal (mkCarrM tx)]])

    -- 2. step_03 StartUnsatisfied: 32,768 B native script + 318 address witnesses (65,525 B / 5 chunks)
    (signerVkh318, addrWits318) = maxAddrWitnesses318
    (_, script32k) = maxNativeScript32KB
    polNat32k = versionedScriptHash 0 script32k
    tfS3 = SF.mkTxFixture SF.baseBody {SF.bStart = 10, SF.bEnd = 20, SF.bAddrWits = addrWits318}
    (refsF7, mkCarrF7) = mkTier3Field tfS3 7
    f7Pre318 = tfS3.tfFields !! 7
    raw65k = script32k <> f7Pre318
    chunks5 = split raw65k -- 5 chunks <= 15,148 B
    c5Refs = [refAt 0x61 i | i <- [0 .. toInteger (length chunks5) - 1]]
    c5Ins = [dataRefIn 0x61 i (B ch) | (i, ch) <- zip [0 ..] chunks5]
    c5Hashes = blake256 <$> chunks5
    tNameS3 = BS.pack cat4 <> SF.hash28 0x53
    stS3In = Constr 0 [B polNat32k, I directionScriptUnsatisfied, B tfS3.tfTxId, B tfS3.tfWitnessSetHash, I 10, I 20, B priorRoot]
    stS3Out =
      Constr
        0
        [ B polNat32k
        , I 32_768
        , I (toInteger (BS.length raw65k))
        , I (32_768 + 3) -- 318 items -> 3-byte array header (99 01 3e)
        , I 318
        , I 0
        , List (B <$> c5Hashes)
        , List []
        , I 10
        , I 20
        , I 0
        , I 0
        , B ""
        , I 0
        , I (-1)
        ]
    (txS3, runsS3) =
      stepRun
        tNameS3
        (refsF7 <> c5Ins)
        stS3In
        evalHash
        stS3Out
        "fraud_proofs/mint_authorization/step_03.main.spend"
        [B SF.nextHash, B SF.terminalHash, B evalHash, B witScanHash, B (SF.symbolBytes SF.threadCs), B certPol]
        (\tx -> Constr 1 [Constr 2 [I 32_768, I (ownInIdx tx), I (outIdxOf (SF.scriptAddress evalHash) tx), List [I (refIdxOf tx r) | r <- c5Refs], SF.witnessOpening tfS3.tfCompactNormal tfS3.tfWitnessSetData (mkCarrF7 tx)]])

    -- 3. evaluate Advance: 16 ops (8 x [Token(sig), Frame]) scanning ALL 318 signers on 65,525 B (5 chunks)
    frameAt i = FrameM "" 2 1026 (1026 - i) 0 0
    stEvIn =
      Constr
        0
        [ B polNat32k
        , I 32_768
        , I (toInteger (BS.length raw65k))
        , I (32_768 + 3)
        , I 318
        , I 318
        , List (B <$> c5Hashes)
        , List (B <$> signerVkh318)
        , I 10
        , I 20
        , I 5 -- past 5-byte `any` header
        , I 1
        , B (hashFrameM (frameAt 0))
        , I 1
        , I (-1)
        ]
    stEvOut =
      Constr
        0
        [ B polNat32k
        , I 32_768
        , I (toInteger (BS.length raw65k))
        , I (32_768 + 3)
        , I 318
        , I 318
        , List (B <$> c5Hashes)
        , List (B <$> signerVkh318)
        , I 10
        , I 20
        , I (5 + 8 * 32)
        , I 9
        , B (hashFrameM (frameAt 8))
        , I 1
        , I (-1)
        ]
    ops16 = concat [[Constr 0 [], Constr 1 [frameDataM (frameAt i)]] | i <- [0 .. 7 :: Integer]]
    (txEval, runsEval) =
      stepRun
        tNameS3
        c5Ins
        stEvIn
        SF.ownScript
        stEvOut
        "fraud_proofs/mint_authorization/evaluate.main.spend"
        [B SF.terminalHash, B (SF.symbolBytes SF.threadCs)]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.ownScript) tx), List [I (refIdxOf tx r) | r <- c5Refs], List ops16]])

    -- 4. witness_scan Advance: 32 KB script_witnesses (3 chunks, batch 16 x 2 KB PlutusV3)
    wits16 = [versionedScriptItem 3 (bytes 1_990 (fromIntegral i)) | i <- [1 .. 16 :: Int]]
    f6Pre32k = fieldOf wits16
    wChunks3 = split f6Pre32k
    w3Refs = [refAt 0x62 i | i <- [0 .. toInteger (length wChunks3) - 1]]
    w3Ins = [dataRefIn 0x62 i (B ch) | (i, ch) <- zip [0 ..] wChunks3]
    w3Hashes = blake256 <$> wChunks3
    accusedPol = SF.hash28 0xee
    stWsIn = Constr 0 [B accusedPol, B tfS3.tfTxId, B priorRoot, I (toInteger (BS.length f6Pre32k)), List (B <$> w3Hashes), I 1, I 0, I 16]
    stWsOut = Constr 0 [B accusedPol, B tfS3.tfTxId, B priorRoot, I (toInteger (BS.length f6Pre32k)), List (B <$> w3Hashes), I (toInteger (BS.length f6Pre32k)), I 16, I 16]
    (txWScan, runsWScan) =
      stepRun
        tNameS3
        w3Ins
        stWsIn
        SF.ownScript
        stWsOut
        "fraud_proofs/mint_authorization/witness_scan.main.spend"
        [B SF.nextHash, B (SF.symbolBytes SF.threadCs)]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.ownScript) tx), List [I (refIdxOf tx r) | r <- w3Refs]]])

    -- 5. step_04 ResolveNext: 819 spend inputs Tier-3 (cursor=818) + 64-depth Branch MPF inline
    tfS4 = SF.mkTxFixture SF.baseBody {SF.bInputs = maxSpendInputs819}
    (refsS4, mkCarrS4) = mkTier3Field tfS4 0
    inp818 = maxSpendInputs819 !! 818
    descForeign = descriptorCbor ((818 :: Integer) `mod` 64) ("\x60" <> SF.hash28 0x11) 2_000_000 3 (SF.hash28 0x55) []
    nS4 = mkBranch64Neighbors 0x54
    priorRoot64 = mkBranch64Root inp818 descForeign nS4
    stS4In = Constr 0 [B accusedPol, B tfS4.tfTxId, B priorRoot64, I 0, I 818]
    stS4Out = Constr 0 [B accusedPol, B tfS4.tfTxId, B priorRoot64, I 0, I 819]
    (txS4, runsS4) =
      stepRun
        tNameS3
        refsS4
        stS4In
        SF.ownScript
        stS4Out
        "fraud_proofs/mint_authorization/step_04.main.spend"
        [B SF.terminalHash, B (SF.symbolBytes SF.threadCs), B certPol]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.ownScript) tx), SF.bodyOpening tfS4.tfCompactNormal (mkCarrS4 tx), B descForeign, List (mkBranchSteps nS4)]])

-- =============================================================================
-- #46: execution_native_script_invalid (Dir A + Dir B on 32 KB script + 318 signers + 64-depth MPF)
-- =============================================================================

executionNativeScriptInvalidMatrix :: TestTree
executionNativeScriptInvalidMatrix =
  testGroup
    "#46 execution_native_script_invalid"
    [ runMatrixCase "execution_native_script_invalid" "DirA" "signers: 318 address witnesses Tier-3 (batch 64 -> 318/318 MMR frontier)" txSigA runsSigA
    , runMatrixCase "execution_native_script_invalid" "DirB" "signers: forced ExecutionNativeScriptFalse on 318 address witnesses Tier-3 (batch 64)" txSigB runsSigB
    , runMatrixCase "execution_native_script_invalid" "DirA" "evaluate: 32 KB native script (8-chunk MMR) + 318-signer MMR (8x SignerAbsent @ depth 8)" txEvA runsEvA
    , runMatrixCase "execution_native_script_invalid" "DirB" "evaluate: 32 KB native script (8-chunk MMR) + 318-signer MMR (8x SignerPresent @ depth 8)" txEvB runsEvB
    , runMatrixCase "execution_native_script_invalid" "DirB" "spend_key: 819 spend inputs Tier-3 + 64-depth Branch MPF (+ mpf_chunked_verify)" txSpdKey runsSpdKey
    , runMatrixCase "execution_native_script_invalid" "DirA" "terminal: accepted Evaluated False (+ mints)" txTermA runsTermA
    , runMatrixCase "execution_native_script_invalid" "DirB" "terminal: forced ExecutionNativeScriptFalse refuted by Evaluated True (+ mints)" txTermB runsTermB
    ]
  where
    cat4 = [0x00, 0x00, 0x00, 0x38]
    tName = BS.pack cat4 <> SF.hash28 0x46
    evalHash = SF.hash28 0x75
    spendRankHash = SF.hash28 0x73
    preRoot = bytes 32 0xaa
    c20 = coordD 2 0
    reasonExecFalse = Constr 38 [I 2, I 0]
    reasonExecSpend = Constr 38 [I 0, I 818]

    -- Shared 318-signer MMR frontier
    (vkh318, addrWits318) = maxAddrWitnesses318
    leaf318 = blake256 <$> vkh318
    peaks254 = peaksOfM (take 254 leaf318)
    peaks318 = peaksOfM leaf318
    peakD (h, d) = Constr 0 [I h, B d]

    mkEvalSt b comm sCnt peaks totLen cur sRoot sDepth pendOpt =
      Constr
        0
        [ b, c20, B comm, I 100, I 200
        , I sCnt, List (peakD <$> peaks)
        , I totLen, I cur, B sRoot, I sDepth
        , maybe none (some . SF.boolD) pendOpt
        ]

    -- 1 & 2. signers (Dir A + Dir B) appending final 64 of 318 signers (254 -> 318)
    tf318 = SF.mkTxFixture SF.baseBody {SF.bStart = 100, SF.bEnd = 200, SF.bAddrWits = addrWits318}
    (refs318, mkCarr318) = mkTier3Field tf318 7
    commDummy = bytes 32 0x92
    mkSignersCase subj compact =
      let b = boundV1D subj compact False preRoot
          stIn = mkEvalSt b commDummy 254 peaks254 0 0 "" 0 Nothing
          stOut = mkEvalSt b commDummy 318 peaks318 0 0 "" 0 Nothing
       in stepRun
            tName
            refs318
            stIn
            evalHash
            stOut
            "fraud_proofs/execution_native_script_invalid/signers.main.spend"
            [B evalHash, B (SF.symbolBytes SF.threadCs), B SF.fpPolicy]
            (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress evalHash) tx), SF.witnessOpening compact tf318.tfWitnessSetData (mkCarr318 tx), I 64]])
    (txSigA, runsSigA) = mkSignersCase (SF.acceptedSubject tf318.tfTxId) tf318.tfCompactNormal
    (txSigB, runsSigB) = mkSignersCase (SF.forcedSubject tf318.tfTxId (bytes 32 0x55) (Just reasonExecFalse)) tf318.tfCompactForced

    -- 3. evaluate Dir A: 32 KB native script (8-chunk MMR) + 8x SignerAbsent @ depth 8
    -- Find first adjacent pair (vkh318!!i, vkh318!!(i+1)) in [0..254] (both at MMR depth 8) with a strict midpoint key
    (absPos, loKey, hiKey, midKey) =
      let cand i =
            let a = vkh318 !! i
                b' = vkh318 !! (i + 1)
                aLast = BS.last a
                m = BS.init a <> BS.singleton (aLast + 1)
             in if aLast < 0xff && a < m && m < b'
                  then Just (i + 1, a, b', m)
                  else Nothing
          found = [x | i <- [0 .. 254], Just x <- [cand i]]
       in case found of
            (x : _) -> x
            [] -> error "Slice4: no gap between adjacent sorted vkh318 keys"
    loSibs = mmrSiblings leaf318 (absPos - 1)
    hiSibs = mmrSiblings leaf318 absPos
    qMidAbs = Constr 1 [I (toInteger absPos), some (Constr 0 [B loKey, List (B <$> loSibs)]), some (Constr 0 [B hiKey, List (B <$> hiSibs)])]
    -- 1022 sig(midKey) inside `any(...)` wrapped in versioned item: 5 + 1022*32 = 32,709 B + 5 B wrapper = 32,714 B -> 8 chunks!
    payAbs32k = "\x82\x02\x99\x03\xfe" <> mconcat (replicate 1022 ("\x82\x00\x58\x1c" <> midKey))
    itemAbs32k = "\x82\x00" <> cborBytes payAbs32k
    (commAbs32k, _, _) = boundedItemCommitmentM 6 0 itemAbs32k
    cpAbs0 = chunkProofAtN 6 0 itemAbs32k 0
    lenAbs32k = toInteger (BS.length itemAbs32k)
    payOffAbs = lenAbs32k - toInteger (BS.length payAbs32k)
    bEvA = boundV1D (SF.acceptedSubject tf318.tfTxId) tf318.tfCompactNormal False preRoot
    -- budget=17 from cur=0: 1 container push + 8 x (1 sig + 1 frame fold) -> cur = payOff+5+8*32, rem=1014, pend=Nothing
    stEvAIn = mkEvalSt bEvA commAbs32k 318 peaks318 0 0 "" 0 Nothing
    stEvAOut = mkEvalSt bEvA commAbs32k 318 peaks318 lenAbs32k (payOffAbs + 5 + 8 * 32) (hashFrameM (FrameM "" 2 1022 1014 0 0)) 1 Nothing
    (txEvA, runsEvA) =
      stepRun
        tName
        []
        stEvAIn
        SF.ownScript
        stEvAOut
        "fraud_proofs/execution_native_script_invalid/evaluate.main.spend"
        [B SF.terminalHash, B (SF.symbolBytes SF.threadCs)]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.ownScript) tx), List [cpAbs0], List [], List (replicate 8 qMidAbs), I 17]])

    -- 4. evaluate Dir B: 32 KB native script (8-chunk MMR) + 8x SignerPresent @ depth 8
    presSibs0 = mmrSiblings leaf318 0
    qPres0 = Constr 0 [I 0, List (B <$> presSibs0)]
    firstVkh = case vkh318 of
      (k : _) -> k
      [] -> error "Slice4: empty vkh318"
    payPres32k = "\x82\x01\x99\x03\xfe" <> mconcat (replicate 1022 ("\x82\x00\x58\x1c" <> firstVkh))
    itemPres32k = "\x82\x00" <> cborBytes payPres32k
    (commPres32k, _, _) = boundedItemCommitmentM 6 0 itemPres32k
    cpPres0 = chunkProofAtN 6 0 itemPres32k 0
    lenPres32k = toInteger (BS.length itemPres32k)
    payOffPres = lenPres32k - toInteger (BS.length payPres32k)
    bEvB = boundV1D (SF.forcedSubject tf318.tfTxId (bytes 32 0x55) (Just reasonExecFalse)) tf318.tfCompactForced False preRoot
    stEvBIn = mkEvalSt bEvB commPres32k 318 peaks318 0 0 "" 0 Nothing
    stEvBOut = mkEvalSt bEvB commPres32k 318 peaks318 lenPres32k (payOffPres + 5 + 8 * 32) (hashFrameM (FrameM "" 1 1022 1014 8 0)) 1 Nothing
    (txEvB, runsEvB) =
      stepRun
        tName
        []
        stEvBIn
        SF.ownScript
        stEvBOut
        "fraud_proofs/execution_native_script_invalid/evaluate.main.spend"
        [B SF.terminalHash, B (SF.symbolBytes SF.threadCs)]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.ownScript) tx), List [cpPres0], List [], List (replicate 8 qPres0), I 17]])

    -- 5. spend_key (Dir B): 819 spend inputs Tier-3 + 64-depth Branch MPF (+ mpf_chunked_verify)
    tfSk = SF.mkTxFixture SF.baseBody {SF.bInputs = maxSpendInputs819}
    (refsSk, mkCarrSk) = mkTier3Field tfSk 0
    inp818 = maxSpendInputs819 !! 818
    descKey818 = descriptorCbor ((818 :: Integer) `mod` 64) ("\x60" <> SF.hash28 0x44) 5_000_000 (-1) "" []
    nSk = mkBranch64Neighbors 0x56
    rootSk64 = mkBranch64Root inp818 descKey818 nSk
    bSk = boundV1D (SF.forcedSubject tfSk.tfTxId (bytes 32 0x55) (Just reasonExecSpend)) tfSk.tfCompactForced False rootSk64
    bIdxSk = boundIndexD bSk (sourceIndexD SF.emptyRoot 0)
    cpSk16 = walkCpAt tfSk.tfTxId 0 maxSpendInputs819 16
    outSk = Constr 0 [cursorD bSk 0 1 (walkDigest cpSk16), B inp818, I 16, SF.boolD False]
    (mpfRefsSk, mpfIdxsSk, mpfRedSk, mpfRunSk) = mkChunkedMpfBundle 0x72 rootSk64 inp818 descKey818 nSk
    txSk0 =
      emptyTx
        { inputs = [SF.threadIn tName (stepDatum (some bIdxSk))]
        , referenceInputs = refsSk <> mpfRefsSk
        , outputs = [SF.nextOut spendRankHash tName (stepDatum (some outSk))]
        , signatories = [prover]
        , withdrawals = [(chunkVerifyCred, 0)]
        }
    redSk =
      Constr
        1
        [ Constr
            0
            [ I (ownInIdx txSk0)
            , I (outIdxOf (SF.scriptAddress spendRankHash) txSk0)
            , I 818
            , SF.bodyOpening tfSk.tfCompactForced (mkCarrSk txSk0)
            , B descKey818
            , Constr 1 [Constr 0 [List (mpfIdxsSk txSk0)]]
            , I 16
            ]
        ]
    txSpdKey = txSk0 {redeemers = [(Spending ownRef, redSk), mpfRedSk txSk0]}
    runsSpdKey =
      [ ScriptRun "fraud_proofs/execution_native_script_invalid/spend_key.main.spend" [B spendRankHash, B (SF.symbolBytes SF.threadCs), B SF.fpPolicy] (spendingContext txSpdKey ownRef)
      , mpfRunSk txSpdKey
      ]

    -- 6 & 7. terminal (Dir A + Dir B + mints)
    termParams = [B (SF.symbolBytes roles.proofPolicy), toData roles.proofAddress, B (SF.symbolBytes roles.threadPolicy)]
    stTermA = Constr 0 [bEvA, Constr 1 [c20, SF.boolD False]]
    stTermB = Constr 0 [bEvB, Constr 1 [c20, SF.boolD True]]
    mkTermRed tx = Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf roles.proofAddress tx), I (redIdxOf tx (Minting roles.proofPolicy))]]
    (txTermA, runsTermA) = finalizeRun tName stTermA [] [] [] "fraud_proofs/execution_native_script_invalid/terminal.main.spend" termParams mkTermRed []
    (txTermB, runsTermB) = finalizeRun tName stTermB [] [] [] "fraud_proofs/execution_native_script_invalid/terminal.main.spend" termParams mkTermRed []

-- =============================================================================
-- #47: value_not_preserved (Staged Union: 819 inputs / 16 KB 1,200-asset output / 908 mint / ForcedTxValid)
-- =============================================================================

valueNotPreservedMatrix :: TestTree
valueNotPreservedMatrix =
  testGroup
    "#47 value_not_preserved"
    [ runMatrixCase "value_not_preserved" "DirA" "union_forced_source: ForcedAcceptedImbalance (ForcedTxValid) + 64-depth Branch MPF" txUfsA runsUfsA
    , runMatrixCase "value_not_preserved" "DirB" "union_forced_source: ForcedConservation (ValueNotPreserved) + 64-depth Branch MPF" txUfsB runsUfsB
    , runMatrixCase "value_not_preserved" "DirA" "union_inputs: 819 spend inputs Tier-3 (cursor=818, ForcedAcceptedImbalance)" txUInp runsUInp
    , runMatrixCase "value_not_preserved" "DirA" "union_input_value: 64-depth Branch MPF inline on pre_utxos_root (1,200-asset descriptor)" txUVal runsUVal
    , runMatrixCase "value_not_preserved" "DirA" "union_output_scan: 16 KB / 1,200-asset output ReferencedChunks (budget=4, assets 1196..1199)" txUScan runsUScan
    , runMatrixCase "value_not_preserved" "DirB" "union_field_grammar: 908 mint policies Tier-3 (batch 16 at tail 892..907)" txUGram runsUGram
    , runMatrixCase "value_not_preserved" "DirA" "union_terminal: ForcedAcceptedImbalance (Token) + 64-depth asset-delta MPF (+ mints)" txUTermA runsUTermA
    , runMatrixCase "value_not_preserved" "DirB" "union_terminal: ForcedConservation (+ mints)" txUTermB runsUTermB
    ]
  where
    cat4 = [0x00, 0x00, 0x00, 0x19]
    eventHash = SF.hash28 0x66
    inputValHash = SF.hash28 0x69
    assetsHash = SF.hash28 0x6a
    grammarHash = SF.hash28 0x6b
    outputsHash = SF.hash28 0x6c
    mintHash = SF.hash28 0x6e
    tSym = SF.symbolBytes SF.threadCs

    polA = SF.hash28 0xa1
    nmA = "TOK_A"
    entAddr = "\x60" <> SF.hash28 0x44
    claimForcedAcc = Constr 2 [Constr 1 [B polA, B nmA], Constr 0 []] -- ForcedAcceptedImbalance(Token, Inflated)
    claimForcedCons = Constr 1 [] -- ForcedConservation
    balanceD tid claim preRoot love assetRoot = Constr 0 [B tid, claim, B preRoot, I love, B assetRoot]
    foldStateD bal cont = Constr 0 [bal, cont]

    -- 1 & 2. union_forced_source (Dir A ForcedTxValid + Dir B ValueNotPreserved, both 64-depth Branch MPF)
    tfFor = SF.mkTxFixture SF.baseBody {SF.bFee = 200_000}
    ordKey = toData (refAt 0x29 0)
    evKeyFor = Constr 1 [ordKey]
    mkUfsCase seed mReason claim =
      let leaf = SF.forcedLeaf tfFor mReason
          ns = mkBranch64Neighbors seed
          fPhas64 = mkBranch64Root (serialise ordKey) (serialise leaf) ns
          fMem64 = Constr 0 [B fPhas64, ordKey, leaf, List (mkBranchSteps ns)]
          hdr =
            case SF.headerDataFor SF.emptyRoot 0 fPhas64 1 100 0 0 of
              Constr 0 fs ->
                let upd i v xs = take i xs <> [v] <> drop (i + 1) xs
                 in Constr 0 (upd 6 (B (bytes 32 0x71)) . upd 7 (B (bytes 32 0x72)) . upd 13 (I 1) . upd 14 (I 1) $ fs)
              other -> other
          tName = SF.threadNameFor cat4 hdr
          stOut = Constr 0 [B tfFor.tfTxId, claim, I 200_000, evKeyFor, B (bytes 32 0x72), I 1, B (bytes 32 0x71), I 1]
       in stepRun
            tName
            []
            claim
            eventHash
            stOut
            "fraud_proofs/value_not_preserved/union_forced_source.main.spend"
            [B eventHash, B tSym]
            (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress eventHash) tx), hdr, fMem64]])
    (txUfsA, runsUfsA) = mkUfsCase 0x57 Nothing claimForcedAcc
    (txUfsB, runsUfsB) = mkUfsCase 0x58 (Just (Constr 46 [])) claimForcedCons

    -- 3. union_inputs: 819 spend inputs Tier-3 (cursor=818, ForcedAcceptedImbalance -> sourceKind=1)
    tf819 = SF.mkTxFixture SF.baseBody {SF.bInputs = maxSpendInputs819}
    (refs819, mkCarr819) = mkTier3Field tf819 0
    tNameU = BS.pack cat4 <> SF.hash28 0x47
    bal819 = balanceD tf819.tfTxId claimForcedAcc SF.emptyRoot (-200_000) nullHash32
    stUInpIn = foldStateD bal819 (Constr 0 [I 818])
    inp818TxId = bytes 30 0x11 <> be 2 818
    inp818OutIdx = (818 :: Integer) `mod` 64
    stUInpOut = foldStateD bal819 (Constr 0 [Constr 0 [B inp818TxId, I inp818OutIdx], I 818, B SF.ownScript])
    (txUInp, runsUInp) =
      stepRun
        tNameU
        refs819
        stUInpIn
        inputValHash
        stUInpOut
        "fraud_proofs/value_not_preserved/union_inputs.main.spend"
        [B inputValHash, B grammarHash, B SF.fpPolicy, B tSym]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress inputValHash) tx), SF.bodyOpening tf819.tfCompactForced (mkCarr819 tx)]])

    -- 4. union_input_value: 64-depth Branch MPF on pre_utxos_root with 1,200-asset descriptor
    assets1200 = [(polA, be 2 (toInteger i), 1 :: Integer) | i <- [0 .. 1_199 :: Int]]
    leaves1200 = [assetLeafHashM p nm q | (p, nm, q) <- assets1200]
    fComm1200 = frontierCommitmentM 1_200 (peaksOfM leaves1200)
    desc1200 = descriptorCbor inp818OutIdx entAddr 5_000_000 (-1) "" assets1200
    nUVal = mkBranch64Neighbors 0x59
    inp818Key = maxSpendInputs819 !! 818
    preRoot1200 = mkBranch64Root inp818Key desc1200 nUVal
    balValIn = balanceD tf819.tfTxId claimForcedAcc preRoot1200 (-200_000) nullHash32
    balValOut = balanceD tf819.tfTxId claimForcedAcc preRoot1200 4_800_000 nullHash32
    stUValIn = foldStateD balValIn (Constr 0 [Constr 0 [B inp818TxId, I inp818OutIdx], I 818, B SF.ownScript])
    stUValOut = foldStateD balValOut (Constr 0 [I 1_200, B fComm1200, I 0, I 1, B SF.ownScript, Constr 0 [I 819]])
    (txUVal, runsUVal) =
      stepRun
        tNameU
        []
        stUValIn
        assetsHash
        stUValOut
        "fraud_proofs/value_not_preserved/union_input_value.main.spend"
        [B assetsHash, B tSym]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress assetsHash) tx), B desc1200, List (mkBranchSteps nUVal)]])

    -- 5. union_output_scan: 16 KB / 1,200-asset output via ReferencedChunks (budget=4 folding final 4 assets 1196..1199)
    -- Map of 3 entries: {0: entAddr(29B), 1: [5_000_000, {polA: {be2(0): 1, ..., be2(1199): 1}}], 2: 11_300B datum}
    -- Value CBOR size: array(1) + coin(5) + polMapHead(1) + polKey(30) + assetMapHead(3) + 1200 * (3 + 1) = 4,840 B <= 5,000 B!
    -- Total output bytes: 1 + 1 + 31 + 1 + 4840 + 1 + 3 + 11300 = 16,178 B <= 16,384 B!
    assetEntry i = cborBytes (be 2 (toInteger i)) <> cborUint 1 -- 4 bytes each
    prefixBeforeAssets = "\xa3\x00" <> cborBytes entAddr <> "\x01\x82" <> cborUint 5_000_000 <> "\xa1\x58\x1c" <> polA <> "\xb9" <> be 2 1_200
    allAssetEntries = mconcat [assetEntry i | i <- [0 .. 1_199 :: Int]]
    datumTail = "\x02\x59" <> be 2 11_300 <> bytes 11_300 0xcd
    out16k = prefixBeforeAssets <> allAssetEntries <> datumTail
    rawOutField = fieldOf [out16k]
    outChunks = split rawOutField -- 2 chunks: 15,148 B + ~1,034 B
    outChunkRefs = [refAt 0x63 i | i <- [0 .. toInteger (length outChunks) - 1]]
    outChunkIns = [dataRefIn 0x63 i (B ch) | (i, ch) <- zip [0 ..] outChunks]
    outChunkDigs = blake256 <$> outChunks
    hdrLenF2 = toInteger (BS.length (arrayHeader 1))
    itemOffF2 = hdrLenF2 + toInteger (BS.length (encItem out16k) - BS.length out16k)
    itemLenF2 = toInteger (BS.length out16k)
    itemD16k =
      Constr
        0
        [ I (toInteger (BS.length rawOutField))
        , List (B <$> outChunkDigs)
        , I 0
        , I itemOffF2
        , I itemLenF2
        , B (bytes 32 0x01)
        , B (bytes 32 0x02)
        , B outputsHash
        , B grammarHash
        ]
    peakD (h, d) = Constr 0 [I h, B d]
    -- Value size before asset 0: array(1) + coin(5) + polMap(1) + polKey(30) + assetMapHead(3) = 40 B
    valSizeHead = 1 + toInteger (BS.length (cborUint 5_000_000)) + 1 + 30 + 3
    cur1196 = toInteger (BS.length prefixBeforeAssets) + 1_196 * 4
    cur1200 = toInteger (BS.length prefixBeforeAssets) + 1_200 * 4
    valSize1196 = valSizeHead + 1_196 * 4
    valSize1200 = valSizeHead + 1_200 * 4
    ctrl1196 =
      Constr
        0
        [ I 1, I 3, I cur1196, I 3, I 0, B entAddr, I 5_000_000, I valSize1196
        , I 1, I 4, I 1_196, B "", B polA, B (be 2 1_195)
        , I 1_196, List (peakD <$> peaksOfM (take 1_196 leaves1200))
        , I (-1), I 0, I 0, I (-1), I (-1), I (-1), I 0
        ]
    ctrl1200 =
      Constr
        0
        [ I 1, I 4, I cur1200, I 3, I 0, B entAddr, I 5_000_000, I valSize1200
        , I 0, I 0, I 0, B polA, B "", B ""
        , I 1_200, List (peakD <$> peaksOfM leaves1200)
        , I (-1), I 0, I 0, I (-1), I (-1), I (-1), I 0
        ]
    stScanIn = foldStateD balValOut (Constr 0 [itemD16k, ctrl1196])
    stScanOut = foldStateD balValOut (Constr 0 [itemD16k, ctrl1200])
    (txUScan, runsUScan) =
      stepRun
        tNameU
        outChunkIns
        stScanIn
        SF.ownScript
        stScanOut
        "fraud_proofs/value_not_preserved/union_output_scan.main.spend"
        [B assetsHash, B tSym]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.ownScript) tx), Constr 1 [List [I (refIdxOf tx r) | r <- outChunkRefs]], I 4]])

    -- 6. union_field_grammar: 908 mint policies Tier-3 (batch 16 at tail 892..907 -> union_mint)
    (_, mintItems908) = maxMintPolicies908
    tfM908 = SF.mkTxFixture SF.baseBody {SF.bMint = mintItems908}
    (refsM908, mkCarrM908) = mkTier3Field tfM908 5
    balM908 = balanceD tfM908.tfTxId claimForcedCons SF.emptyRoot 0 nullHash32
    gCp892 = grammarCpAt tfM908.tfTxId 5 mintItems908 892
    wCpM0 = walkCpAt tfM908.tfTxId 5 mintItems908 0
    stGrIn = foldStateD balM908 (Constr 0 [I 5, some (B (grammarDigest gCp892))])
    stGrOut = foldStateD balM908 (Constr 0 [Constr 0 [I 5, B (walkDigest wCpM0), B SF.ownScript], none, none])
    (txUGram, runsUGram) =
      stepRun
        tNameU
        refsM908
        stGrIn
        mintHash
        stGrOut
        "fraud_proofs/value_not_preserved/union_field_grammar.main.spend"
        [B outputsHash, B mintHash, B SF.fpPolicy, B tSym]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress mintHash) tx), SF.bodyOpening tfM908.tfCompactForced (mkCarrM908 tx), B gCp892]])

    -- 7 & 8. union_terminal (Dir A ForcedAcceptedImbalance Token + 64-depth MPF, Dir B ForcedConservation)
    termParams = [B (SF.symbolBytes roles.proofPolicy), toData roles.proofAddress, B (SF.symbolBytes roles.threadPolicy)]
    nDelta64 = mkBranch64Neighbors 0x5a
    deltaVal = I (-100_000_000)
    assetDeltaRoot64 = mkBranch64Root (polA <> nmA) (serialise deltaVal) nDelta64
    stUTermA = foldStateD (balanceD tf819.tfTxId claimForcedAcc preRoot1200 0 assetDeltaRoot64) (Constr 0 [])
    stUTermB = foldStateD (balanceD tf819.tfTxId claimForcedCons preRoot1200 0 nullHash32) (Constr 0 [])
    witTok64 = some (Constr 0 [deltaVal, List (mkBranchSteps nDelta64)])
    mkUTermRed wit tx = Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf roles.proofAddress tx), I (redIdxOf tx (Minting roles.proofPolicy)), wit]]
    (txUTermA, runsUTermA) = finalizeRun tNameU stUTermA [] [] [] "fraud_proofs/value_not_preserved/union_terminal.main.spend" termParams (mkUTermRed witTok64) []
    (txUTermB, runsUTermB) = finalizeRun tNameU stUTermB [] [] [] "fraud_proofs/value_not_preserved/union_terminal.main.spend" termParams (mkUTermRed none) []

-- =============================================================================
-- #48: transition_trace (4x 64-depth Branch MPF via StructuredDataCarriage + co-executing yields/mints)
-- =============================================================================

transitionTraceMatrix :: TestTree
transitionTraceMatrix =
  testGroup
    "#48 transition_trace"
    [ runMatrixCase "transition_trace" "DirA" "route_v1 (Arm 1 StructuredCarriage): 4x 64-depth ValidWithdrawalTransition" txRoute runsRoute
    , runMatrixCase "transition_trace" "DirA" "withdrawal_v1: 4x 64-depth Branch MPF (2x32 ListParts) (+ mints)" txWd runsWd
    , runMatrixCase "transition_trace" "DirA" "control_v1: 2x 64-depth TraceLinkFault (+ mints)" txCtrl runsCtrl
    , runMatrixCase "transition_trace" "DirA" "source_v1: 2x 64-depth SourcePhaseMismatch (+ mints)" txSrc runsSrc
    , runMatrixCase "transition_trace" "DirA" "forced_v1: 3x 64-depth InvalidForcedTransactionNoOpTransition (+ mints)" txFor runsFor
    , runMatrixCase "transition_trace" "DirA" "duplicate_v1: 2x 64-depth DuplicateTraceEvent (+ mints)" txDup runsDup
    , runMatrixCase "transition_trace" "DirA" "l1_event_v1 + l1_event_yield.timing: 64-depth OmittedDueDeposit (+ timing + mints)" txL1 runsL1
    , runMatrixCase "transition_trace" "DirA" "accepted_transaction_v1 (Phase 6): 3x 64-depth L2TransactionTransition" txL2Ph6 runsL2Ph6
    , runMatrixCase "transition_trace" "DirA" "accepted_transaction_v1 (Phase 5) + l2_replay: 3x 64-depth L2 finalize (+ replay + mints)" txL2Fin runsL2Fin
    , runMatrixCase "transition_trace" "DirA" "deposit_v1 (Phase 6): 4x 64-depth ValidDepositTransition" txDepPh6 runsDepPh6
    , runMatrixCase "transition_trace" "DirA" "deposit_v1 (Phase 0) + deposit_yields.projection: 4x 64-depth Deposit projection" txDepPh0 runsDepPh0
    , runMatrixCase "transition_trace" "DirA" "deposit_v1 (Phase 4) + l2_replay: 64-depth InsertWitness replay" txDepPh4 runsDepPh4
    ]
  where
    symB = SF.symbolBytes
    directParams = [B (symB TTM.ttRoles.threadPolicy), B (symB TTM.ttRoles.proofPolicy), toData TTM.ttRoles.proofAddress]
    routeParams = [List (B <$> TTM.finalHashes), B (symB TTM.ttRoles.threadPolicy)]
    accTxParams = [B (symB TTM.ttRoles.threadPolicy), B (symB TTM.ttRoles.proofPolicy), toData TTM.ttRoles.proofAddress, B TTM.authPolicy]
    depV1Params = [B (symB TTM.ttRoles.threadPolicy), B (symB TTM.ttRoles.proofPolicy), toData TTM.ttRoles.proofAddress, B TTM.authPolicy, B TTM.hubHash]
    timingParams = [B TTM.dispatcherHash, B (symB TTM.ttRoles.threadPolicy), B TTM.hubHash, toData TTM.retAddr, toData TTM.retAddr, I 512, I 5000]
    depProjParams = [B TTM.dispatcherHash, B TTM.hubHash, toData TTM.retAddr, I 512, I 5000]
    dispParam = [B TTM.dispatcherHash]

    mkTailProofTree tag idx headRef proofRefs =
      let proofTree = case proofRefs of
            [r] -> sdcRef (idx r)
            rs -> sdcListParts (sdcRef . idx <$> rs)
       in sdcConstr tag (sdcListParts [sdcRef (idx headRef), sdcListItems [proofTree]])

    -- Helper for finalizing direct_v1 via StructuredDataCarriage + co-executing mints
    directFinMatrix title hdr refs mkEv =
      let nm = TTM.threadNameForHdr hdr
          hh = TTM.blake224 (serialise hdr)
          st = Constr 1 [B hh]
          mkRed tx =
            Constr
              1
              [ Constr
                  0
                  [ I (ownInIdx tx)
                  , I (outIdxOf roles.proofAddress tx)
                  , I 0
                  , I (redIdxOf tx (Minting roles.proofPolicy))
                  , mkEv tx
                  ]
              ]
       in finalizeRun nm st refs [] [] title directParams mkRed []

    -- 1 & 2. 4x 64-depth ValidWithdrawalTransition (route_v1 + withdrawal_v1)
    evKeyW = Constr 0 [TTM.wdrIdAuth]
    e2sValW = Constr 0 [I 0, Constr 0 []]
    wdrL2Key = TTM.outrefKey (TTM.h32 0x7e) 1
    nWdT = TTM.mkBranch64Neighbors 0x61
    nWdE = TTM.mkBranch64Neighbors 0x62
    nWdS = TTM.mkBranch64Neighbors 0x63
    nWdD = TTM.mkBranch64Neighbors 0x64
    (wdPreRoot, _wdPostRoot) = TTM.mkBranch64DeleteRoots wdrL2Key "utxo-for-withdrawal-64" nWdD
    stepWd = TTM.mkStep 0 evKeyW 0 wdPreRoot (TTM.h32 0xfe) 0 0
    tPhasWd = TTM.mkBranch64Root (serialise (I 0)) (serialise stepWd) nWdT
    tRootWd = TTM.countedRoot 4 tPhasWd 1
    e2sPhasWd = TTM.mkBranch64Root (serialise evKeyW) (serialise e2sValW) nWdE
    e2sRootWd = TTM.countedRoot 5 e2sPhasWd 1
    wPhasWd = TTM.mkBranch64Root (serialise TTM.wdrIdAuth) (serialise TTM.wdrInfoValid) nWdS
    wRootWd = TTM.countedRoot 0 wPhasWd 1
    hdrWd = TTM.mkHeader TTM.defaultHdrCfg {TTM.hcPrevUtxos = wdPreRoot, TTM.hcWdRoot = wRootWd, TTM.hcTraceRoot = tRootWd, TTM.hcE2sRoot = e2sRootWd, TTM.hcWdCnt = 1, TTM.hcTotalCnt = 1, TTM.hcStepCnt = 1}
    hHashWd = TTM.blake224 (serialise hdrWd)
    rWEnv = refAt 0xd1 0
    rWTH = refAt 0xd1 1
    rWTP0 = refAt 0xd1 2
    rWTP1 = refAt 0xd1 3
    rWEH = refAt 0xd1 4
    rWEP0 = refAt 0xd1 5
    rWEP1 = refAt 0xd1 6
    rWSH = refAt 0xd1 7
    rWSP0 = refAt 0xd1 8
    rWSP1 = refAt 0xd1 9
    rWDH = refAt 0xd1 10
    rWDP0 = refAt 0xd1 11
    rWDP1 = refAt 0xd1 12
    split32 ns = let ss = TTM.mkBranch64Steps ns in (take 32 ss, drop 32 ss)
    (sWT0, sWT1) = split32 nWdT
    (sWE0, sWE1) = split32 nWdE
    (sWS0, sWS1) = split32 nWdS
    (sWD0, sWD1) = split32 nWdD
    wdRefsSplit =
      [ TTM.dataRefIn rWEnv (List [B hHashWd, hdrWd])
      , TTM.dataRefIn rWTH (List [Constr 4 [], B tRootWd, B tPhasWd, I 1, I 0, stepWd])
      , TTM.dataRefIn rWTP0 (List sWT0)
      , TTM.dataRefIn rWTP1 (List sWT1)
      , TTM.dataRefIn rWEH (List [Constr 5 [], B e2sRootWd, B e2sPhasWd, I 1, evKeyW, e2sValW])
      , TTM.dataRefIn rWEP0 (List sWE0)
      , TTM.dataRefIn rWEP1 (List sWE1)
      , TTM.dataRefIn rWSH (List [Constr 0 [], B wRootWd, B wPhasWd, I 1, TTM.wdrIdAuth, TTM.wdrInfoValid])
      , TTM.dataRefIn rWSP0 (List sWS0)
      , TTM.dataRefIn rWSP1 (List sWS1)
      , TTM.dataRefIn rWDH (List [B wdrL2Key, B "utxo-for-withdrawal-64", B ""])
      , TTM.dataRefIn rWDP0 (List sWD0)
      , TTM.dataRefIn rWDP1 (List sWD1)
      ]
    wdMkEvSplit tx =
      let idx = refIdxOf tx
          tpT = mkTailProofTree 0 idx rWTH [rWTP0, rWTP1]
          e2T = mkTailProofTree 0 idx rWEH [rWEP0, rWEP1]
          smT = mkTailProofTree 0 idx rWSH [rWSP0, rWSP1]
          dlT = mkTailProofTree 0 idx rWDH [rWDP0, rWDP1]
          faultT = sdcConstr 4 (sdcListItems [sdcConstr 0 (sdcListItems [tpT, e2T, smT, dlT])])
       in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx rWEnv), sdcListItems [faultT]]))
    nmWd = TTM.threadNameForHdr hdrWd
    txRoute0 =
      emptyTx
        { inputs = [TTM.threadInAt TTM.ownHash nmWd (stepDatum none)]
        , referenceInputs = wdRefsSplit
        , outputs = [TTM.threadOutAt (TTM.finalHashes !! 2) nmWd (stepDatum (some (Constr 1 [B hHashWd])))]
        , signatories = [prover]
        }
    txRoute = txRoute0 {redeemers = [(Spending ownRef, Constr 1 [Constr 1 [I (ownInIdx txRoute0), I 0, wdMkEvSplit txRoute0]])]}
    runsRoute = [ScriptRun "fraud_proofs/transition_trace/route_v1.main.spend" routeParams (spendingContext txRoute ownRef)]
    (txWd, runsWd) = directFinMatrix "fraud_proofs/transition_trace/withdrawal_v1.main.spend" hdrWd wdRefsSplit wdMkEvSplit

    -- 3. control_v1: 2x 64-depth TraceLinkFault
    stepCL = TTM.mkStep 0 evKeyW 0 TTM.emptyRoot (TTM.h32 0x11) 0 0
    stepCU = TTM.mkStep 1 (Constr 3 [TTM.depIdAuth]) 3 (TTM.h32 0x22) TTM.emptyRoot 0 0
    (tPhasCL, stepsCL, stepsCU) = mkTwoLeafBranch64 (serialise (I 0), serialise stepCL) 0x71 (serialise (I 1), serialise stepCU) 0x72
    tRootCL = TTM.countedRoot 4 tPhasCL 2
    hdrCtrl = TTM.mkHeader TTM.defaultHdrCfg {TTM.hcTraceRoot = tRootCL, TTM.hcWdCnt = 1, TTM.hcDepCnt = 1, TTM.hcTotalCnt = 2, TTM.hcStepCnt = 2}
    hHashCtrl = TTM.blake224 (serialise hdrCtrl)
    ctrlRefs =
      [ TTM.dataRefIn (refAt 0xd2 0) (List [B hHashCtrl, hdrCtrl])
      , TTM.dataRefIn (refAt 0xd2 1) (List [Constr 4 [], B tRootCL, B tPhasCL, I 2, I 0, stepCL])
      , TTM.dataRefIn (refAt 0xd2 2) (List stepsCL)
      , TTM.dataRefIn (refAt 0xd2 3) (List [Constr 4 [], B tRootCL, B tPhasCL, I 2, I 1, stepCU])
      , TTM.dataRefIn (refAt 0xd2 4) (List stepsCU)
      ]
    ctrlMkEv tx =
      let idx = refIdxOf tx
          lT = mkTailProofTree 0 idx (refAt 0xd2 1) [refAt 0xd2 2]
          uT = mkTailProofTree 0 idx (refAt 0xd2 3) [refAt 0xd2 4]
          faultT = sdcConstr 1 (sdcListItems [sdcConstr 0 (sdcListItems [lT, uT])])
       in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx (refAt 0xd2 0)), sdcListItems [faultT]]))
    (txCtrl, runsCtrl) = directFinMatrix "fraud_proofs/transition_trace/control_v1.main.spend" hdrCtrl ctrlRefs ctrlMkEv

    -- 4. source_v1: 2x 64-depth SourcePhaseMismatch
    stepSP = TTM.mkStep 0 evKeyW 3 TTM.emptyRoot TTM.emptyRoot 0 0
    nSPT = TTM.mkBranch64Neighbors 0x73
    nSPW = TTM.mkBranch64Neighbors 0x74
    tPhasSP = TTM.mkBranch64Root (serialise (I 0)) (serialise stepSP) nSPT
    tRootSP = TTM.countedRoot 4 tPhasSP 1
    wPhasSP = TTM.mkBranch64Root (serialise TTM.wdrIdAuth) (serialise TTM.wdrInfoValid) nSPW
    wRootSP = TTM.countedRoot 0 wPhasSP 1
    hdrSrc = TTM.mkHeader TTM.defaultHdrCfg {TTM.hcWdRoot = wRootSP, TTM.hcTraceRoot = tRootSP, TTM.hcWdCnt = 1, TTM.hcTotalCnt = 1, TTM.hcStepCnt = 1}
    hHashSrc = TTM.blake224 (serialise hdrSrc)
    srcRefs =
      [ TTM.dataRefIn (refAt 0xd3 0) (List [B hHashSrc, hdrSrc])
      , TTM.dataRefIn (refAt 0xd3 1) (List [Constr 4 [], B tRootSP, B tPhasSP, I 1, I 0, stepSP])
      , TTM.dataRefIn (refAt 0xd3 2) (List (TTM.mkBranch64Steps nSPT))
      , TTM.dataRefIn (refAt 0xd3 3) (List [TTM.wdrIdAuth, B (blake256 (serialise TTM.wdrInfoValid)), B wPhasSP])
      , TTM.dataRefIn (refAt 0xd3 4) (List (TTM.mkBranch64Steps nSPW))
      ]
    srcMkEv tx =
      let idx = refIdxOf tx
          tpT = mkTailProofTree 0 idx (refAt 0xd3 1) [refAt 0xd3 2]
          skT = mkTailProofTree 0 idx (refAt 0xd3 3) [refAt 0xd3 4]
          faultT = sdcConstr 3 (sdcListItems [sdcConstr 2 (sdcListItems [tpT, skT])])
       in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx (refAt 0xd3 0)), sdcListItems [faultT]]))
    (txSrc, runsSrc) = directFinMatrix "fraud_proofs/transition_trace/source_v1.main.spend" hdrSrc srcRefs srcMkEv

    -- 5. forced_v1: 3x 64-depth InvalidForcedTransactionNoOpTransition
    evKeyF = Constr 1 [TTM.txOrderIdAuth]
    e2sValF = Constr 0 [I 0, Constr 1 []]
    stepF = TTM.mkStep 0 evKeyF 1 TTM.emptyRoot (TTM.h32 0x77) 0 0
    nFT = TTM.mkBranch64Neighbors 0x75
    nFE = TTM.mkBranch64Neighbors 0x76
    nFS = TTM.mkBranch64Neighbors 0x77
    tPhasF = TTM.mkBranch64Root (serialise (I 0)) (serialise stepF) nFT
    tRootF = TTM.countedRoot 4 tPhasF 1
    e2sPhasF = TTM.mkBranch64Root (serialise evKeyF) (serialise e2sValF) nFE
    e2sRootF = TTM.countedRoot 5 e2sPhasF 1
    fPhasI = TTM.mkBranch64Root (serialise TTM.txOrderIdAuth) (serialise TTM.forcedLeafInvalid) nFS
    fRootI = TTM.countedRoot 1 fPhasI 1
    hdrFor = TTM.mkHeader TTM.defaultHdrCfg {TTM.hcForcedRoot = fRootI, TTM.hcTraceRoot = tRootF, TTM.hcE2sRoot = e2sRootF, TTM.hcForcedCnt = 1, TTM.hcTotalCnt = 1, TTM.hcStepCnt = 1}
    hHashFor = TTM.blake224 (serialise hdrFor)
    forRefs =
      [ TTM.dataRefIn (refAt 0xd4 0) (List [B hHashFor, hdrFor])
      , TTM.dataRefIn (refAt 0xd4 1) (List [Constr 4 [], B tRootF, B tPhasF, I 1, I 0, stepF])
      , TTM.dataRefIn (refAt 0xd4 2) (List (TTM.mkBranch64Steps nFT))
      , TTM.dataRefIn (refAt 0xd4 3) (List [Constr 5 [], B e2sRootF, B e2sPhasF, I 1, evKeyF, e2sValF])
      , TTM.dataRefIn (refAt 0xd4 4) (List (TTM.mkBranch64Steps nFE))
      , TTM.dataRefIn (refAt 0xd4 5) (List [Constr 1 [], B fRootI, B fPhasI, I 1, TTM.txOrderIdAuth, TTM.forcedLeafInvalid])
      , TTM.dataRefIn (refAt 0xd4 6) (List (TTM.mkBranch64Steps nFS))
      ]
    forMkEv tx =
      let idx = refIdxOf tx
          tpT = mkTailProofTree 0 idx (refAt 0xd4 1) [refAt 0xd4 2]
          e2T = mkTailProofTree 0 idx (refAt 0xd4 3) [refAt 0xd4 4]
          smT = mkTailProofTree 0 idx (refAt 0xd4 5) [refAt 0xd4 6]
          faultT = sdcConstr 4 (sdcListItems [sdcConstr 2 (sdcListItems [tpT, e2T, smT])])
       in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx (refAt 0xd4 0)), sdcListItems [faultT]]))
    (txFor, runsFor) = directFinMatrix "fraud_proofs/transition_trace/forced_v1.main.spend" hdrFor forRefs forMkEv

    -- 6. duplicate_v1: 2x 64-depth DuplicateTraceEvent
    stepD0 = TTM.mkStep 0 evKeyW 0 TTM.emptyRoot TTM.emptyRoot 0 0
    stepD1 = TTM.mkStep 1 evKeyW 0 TTM.emptyRoot TTM.emptyRoot 0 0
    (tPhasDup, stepsDup0, stepsDup1) = mkTwoLeafBranch64 (serialise (I 0), serialise stepD0) 0x78 (serialise (I 1), serialise stepD1) 0x79
    tRootDup = TTM.countedRoot 4 tPhasDup 2
    hdrDup = TTM.mkHeader TTM.defaultHdrCfg {TTM.hcTraceRoot = tRootDup, TTM.hcWdCnt = 2, TTM.hcTotalCnt = 2, TTM.hcStepCnt = 2}
    hHashDup = TTM.blake224 (serialise hdrDup)
    dupRefs =
      [ TTM.dataRefIn (refAt 0xd5 0) (List [B hHashDup, hdrDup])
      , TTM.dataRefIn (refAt 0xd5 1) (List [Constr 4 [], B tRootDup, B tPhasDup, I 2, I 0, stepD0])
      , TTM.dataRefIn (refAt 0xd5 2) (List stepsDup0)
      , TTM.dataRefIn (refAt 0xd5 3) (List [Constr 4 [], B tRootDup, B tPhasDup, I 2, I 1, stepD1])
      , TTM.dataRefIn (refAt 0xd5 4) (List stepsDup1)
      ]
    dupMkEv tx =
      let idx = refIdxOf tx
          lT = mkTailProofTree 0 idx (refAt 0xd5 1) [refAt 0xd5 2]
          rT = mkTailProofTree 0 idx (refAt 0xd5 3) [refAt 0xd5 4]
          faultT = sdcConstr 6 (sdcListItems [lT, rT])
       in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx (refAt 0xd5 0)), sdcListItems [faultT]]))
    (txDup, runsDup) = directFinMatrix "fraud_proofs/transition_trace/duplicate_v1.main.spend" hdrDup dupRefs dupMkEv

    -- 7. l1_event_v1 + l1_event_yield.timing + mints (ALL 4 co-executing in ONE L1 tx!)
    nL1D = TTM.mkBranch64Neighbors 0x7a
    dPhasNm = TTM.mkBranch64NonMemRoot (serialise TTM.depIdAuth) nL1D
    dRootNm = TTM.countedRoot 3 dPhasNm 1
    hdrL1Dep = TTM.mkHeader TTM.defaultHdrCfg {TTM.hcDepRoot = dRootNm, TTM.hcDepCnt = 1, TTM.hcTotalCnt = 1, TTM.hcStepCnt = 1}
    hHashL1Dep = TTM.blake224 (serialise hdrL1Dep)
    nmL1Dep = TTM.threadNameForHdr hdrL1Dep
    depPayload = Constr 0 [Constr 0 [TTM.depIdAuth, TTM.depInfoAuth]]
    (depOrderIn, depComm) = TTM.mkOrderRefIn TTM.depPolicy TTM.depAddr depPayload 1500
    l1DepRefs =
      [ TTM.dataRefIn (refAt 0xd6 0) (List [B hHashL1Dep, hdrL1Dep])
      , TTM.dataRefIn (refAt 0xd6 1) (List [Constr 3 [], B dRootNm, B dPhasNm, I 1, TTM.depIdAuth])
      , TTM.dataRefIn (refAt 0xd6 2) (List (TTM.mkBranch64Steps nL1D))
      ]
    l1DepMkEv tx =
      let idx = refIdxOf tx
          nmT = mkTailProofTree 0 idx (refAt 0xd6 1) [refAt 0xd6 2]
          faultT = sdcConstr 5 (sdcListItems [sdcConstr 0 (sdcListItems [nmT])])
       in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx (refAt 0xd6 0)), sdcListItems [faultT]]))
    yHashL1 = bytes 28 0xe3
    yCredL1 = ScriptCredential (ScriptHash (toBuiltin yHashL1))
    sqInL1 = TxInInfo TTM.sqRef (TTM.sqNodeOut TTM.sqHash hdrL1Dep TTM.catchUpBlockTime (some (B nmL1Dep)))
    (txL1Base, _) =
      finalizeRun
        nmL1Dep
        (Constr 1 [B hHashL1Dep, I 0])
        ([TTM.hubRefIn, sqInL1, depOrderIn, TTM.yieldRefIn l1EventYieldRole yHashL1] <> l1DepRefs)
        [(yCredL1, 0)]
        [(Rewarding yCredL1, I 0)]
        "fraud_proofs/transition_trace/l1_event_v1.main.spend"
        depV1Params
        (\tx -> Constr 1 [TTM.mkL1EventCarriedArgsD (ownInIdx tx) (outIdxOf roles.proofAddress tx) (refIdxOf tx TTM.hubRef) (redIdxOf tx (Minting roles.proofPolicy)) (refIdxOf tx TTM.histRef) none (Constr 1 [I (refIdxOf tx TTM.sqRef)]) (refIdxOf tx TTM.yieldRef) (l1DepMkEv tx)])
        []
    txL1 = txL1Base {validRange = TTM.closedRange (TTM.catchUpBlockTime + 100) (TTM.catchUpBlockTime + 500)}
    runsL1 =
      [ ScriptRun "fraud_proofs/transition_trace/l1_event_v1.main.spend" depV1Params (spendingContext txL1 ownRef)
      , ScriptRun "fraud_proofs/transition_trace/l1_event_yield.timing.withdraw" timingParams (rewardingContext txL1 yCredL1)
      , ScriptRun "computation_thread.mint.mint" threadMintParams (mintingContext txL1 roles.threadPolicy)
      , ScriptRun "fraud_proof.mint.mint" proofMintParams (mintingContext txL1 roles.proofPolicy)
      ]

    -- 8 & 9. accepted_transaction_v1 (Phase 6) + (Phase 5 + l2_replay + mints) on 3x 64-depth L2
    inp0Item = SF.inputItem (TTM.h32 0x7e) 1
    tfL2 = SF.mkTxFixture SF.baseBody {SF.bInputs = [inp0Item], SF.bOutputs = [TTM.baseOutCbor]}
    leafL2 = Constr 0 [B tfL2.tfTxId, Constr 0 [B tfL2.tfCompactNormal, B tfL2.tfWitnessSetCbor, B tfL2.tfLengthsCbor]]
    l2ValBytes = serialise leafL2
    evKeyL2 = Constr 2 [B tfL2.tfTxId]
    e2sValL2 = Constr 0 [I 0, Constr 2 []]
    prePhasL2 = TTM.mkSingleLeafPair inp0Item "old-utxo"
    stepL2 = TTM.mkStep 0 evKeyL2 2 prePhasL2 (TTM.h32 0xaa) 0 0
    nL2T = TTM.mkBranch64Neighbors 0x81
    nL2E = TTM.mkBranch64Neighbors 0x82
    nL2S = TTM.mkBranch64Neighbors 0x83
    tPhasL2 = TTM.mkBranch64Root (serialise (I 0)) (serialise stepL2) nL2T
    tRootL2 = TTM.countedRoot 4 tPhasL2 1
    e2sPhasL2 = TTM.mkBranch64Root (serialise evKeyL2) (serialise e2sValL2) nL2E
    e2sRootL2 = TTM.countedRoot 5 e2sPhasL2 1
    l2Phas = TTM.mkBranch64Root tfL2.tfTxId l2ValBytes nL2S
    l2Root = TTM.countedRoot 2 l2Phas 1
    hdrL2 = TTM.mkHeader TTM.defaultHdrCfg {TTM.hcPrevUtxos = prePhasL2, TTM.hcTxsRoot = l2Root, TTM.hcTraceRoot = tRootL2, TTM.hcE2sRoot = e2sRootL2, TTM.hcL2Cnt = 1, TTM.hcTotalCnt = 1, TTM.hcStepCnt = 1}
    hHashL2 = TTM.blake224 (serialise hdrL2)
    nmL2 = TTM.threadNameForHdr hdrL2
    commitL2 = TTM.yieldStructCommitM hHashL2 hdrL2 4 stepL2 (B tfL2.tfTxId) l2ValBytes Nothing
    l2Refs =
      [ TTM.dataRefIn (refAt 0xd8 0) (List [B hHashL2, hdrL2])
      , TTM.dataRefIn (refAt 0xd8 1) (List [Constr 4 [], B tRootL2, B tPhasL2, I 1, I 0, stepL2])
      , TTM.dataRefIn (refAt 0xd8 2) (List (TTM.mkBranch64Steps nL2T))
      , TTM.dataRefIn (refAt 0xd8 3) (List [Constr 5 [], B e2sRootL2, B e2sPhasL2, I 1, evKeyL2, e2sValL2])
      , TTM.dataRefIn (refAt 0xd8 4) (List (TTM.mkBranch64Steps nL2E))
      , TTM.dataRefIn (refAt 0xd8 5) (List [Constr 2 [], B l2Root, B l2Phas, I 1, B tfL2.tfTxId, B l2ValBytes])
      , TTM.dataRefIn (refAt 0xd8 6) (List (TTM.mkBranch64Steps nL2S))
      ]
    l2MkEv tx =
      let idx = refIdxOf tx
          tpT = mkTailProofTree 0 idx (refAt 0xd8 1) [refAt 0xd8 2]
          e2T = mkTailProofTree 0 idx (refAt 0xd8 3) [refAt 0xd8 4]
          smT = mkTailProofTree 0 idx (refAt 0xd8 5) [refAt 0xd8 6]
          faultT = sdcConstr 4 (sdcListItems [sdcConstr 4 (sdcListItems [tpT, e2T, smT])])
       in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx (refAt 0xd8 0)), sdcListItems [faultT]]))
    stL2_6 = TTM.initialStateStructuredD 0 commitL2
    stL2_0 = TTM.updateStateD stL2_6 [(1, I 0)]
    inFieldL2 = tfL2.tfFields !! 0
    inStartHashL2 = walkDigest (walkCheckpoint tfL2.tfTxId 0 (toInteger (BS.length inFieldL2)) 1 0 1)
    stL2_5 = TTM.updateStateD stL2_0 [(1, I 5), (3, B tfL2.tfTxId), (4, B inStartHashL2), (9, B (TTM.h32 0xbb))]
    (txL2Ph6, runsL2Ph6) =
      stepRun
        nmL2
        l2Refs
        stL2_6
        TTM.ownHash
        stL2_0
        "fraud_proofs/transition_trace/accepted_transaction_v1.main.spend"
        accTxParams
        (\tx -> Constr 1 [TTM.mkYieldArgsCarrierD (ownInIdx tx) 0 0 0 [] (l2MkEv tx) [] 0 none none none])
    yHashL2Rep = bytes 28 0xe4
    yCredL2Rep = ScriptCredential (ScriptHash (toBuiltin yHashL2Rep))
    (txL2Fin, runsL2Fin) =
      finalizeRun
        nmL2
        stL2_5
        (TTM.yieldRefIn l2ReplayRole yHashL2Rep : l2Refs)
        [(yCredL2Rep, 0)]
        [(Rewarding yCredL2Rep, I 0)]
        "fraud_proofs/transition_trace/accepted_transaction_v1.main.spend"
        accTxParams
        (\tx -> Constr 1 [TTM.mkYieldArgsCarrierD (ownInIdx tx) (outIdxOf roles.proofAddress tx) 0 (redIdxOf tx (Minting roles.proofPolicy)) [refIdxOf tx TTM.yieldRef] (l2MkEv tx) [] 0 none none none])
        [\tx -> ScriptRun "fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay.withdraw" dispParam (rewardingContext tx yCredL2Rep)]

    -- 10, 11, 12. deposit_v1 (Phase 6, Phase 0 + projection, Phase 4 + l2_replay 64-depth InsertWitness)
    evKeyDep = Constr 3 [TTM.depIdAuth]
    e2sValDep = Constr 0 [I 0, Constr 3 []]
    depProjKey = TTM.outrefKey (TTM.h32 0x7a) 3
    depInfoBytes = serialise TTM.depInfoAuth
    baseOutDescAt3 = BS.take 2 TTM.baseOutDesc <> "\x03" <> BS.drop 3 TTM.baseOutDesc
    nDepT = TTM.mkBranch64Neighbors 0x91
    nDepE = TTM.mkBranch64Neighbors 0x92
    nDepS = TTM.mkBranch64Neighbors 0x93
    nDepP = TTM.mkBranch64Neighbors 0x94
    (depPreRoot, depPostRoot) = TTM.mkBranch64InsertRoots depProjKey baseOutDescAt3 nDepP
    stepDep = TTM.mkStep 0 evKeyDep 3 depPreRoot (TTM.h32 0xaa) 0 0
    tPhasDep = TTM.mkBranch64Root (serialise (I 0)) (serialise stepDep) nDepT
    tRootDep = TTM.countedRoot 4 tPhasDep 1
    e2sPhasDep = TTM.mkBranch64Root (serialise evKeyDep) (serialise e2sValDep) nDepE
    e2sRootDep = TTM.countedRoot 5 e2sPhasDep 1
    dPhasDep = TTM.mkBranch64Root (serialise TTM.depIdAuth) depInfoBytes nDepS
    dRootDep = TTM.countedRoot 3 dPhasDep 1
    hdrDep = TTM.mkHeader TTM.defaultHdrCfg {TTM.hcPrevUtxos = depPreRoot, TTM.hcDepRoot = dRootDep, TTM.hcTraceRoot = tRootDep, TTM.hcE2sRoot = e2sRootDep, TTM.hcDepCnt = 1, TTM.hcTotalCnt = 1, TTM.hcStepCnt = 1}
    hHashDep = TTM.blake224 (serialise hdrDep)
    nmDep = TTM.threadNameForHdr hdrDep
    commitDep = TTM.yieldStructCommitM hHashDep hdrDep 3 stepDep TTM.depIdAuth depInfoBytes (Just (B depProjKey, baseOutDescAt3))
    depRefs =
      [ TTM.dataRefIn (refAt 0xd9 0) (List [B hHashDep, hdrDep])
      , TTM.dataRefIn (refAt 0xd9 1) (List [Constr 4 [], B tRootDep, B tPhasDep, I 1, I 0, stepDep])
      , TTM.dataRefIn (refAt 0xd9 2) (List (TTM.mkBranch64Steps nDepT))
      , TTM.dataRefIn (refAt 0xd9 3) (List [Constr 5 [], B e2sRootDep, B e2sPhasDep, I 1, evKeyDep, e2sValDep])
      , TTM.dataRefIn (refAt 0xd9 4) (List (TTM.mkBranch64Steps nDepE))
      , TTM.dataRefIn (refAt 0xd9 5) (List [Constr 3 [], B dRootDep, B dPhasDep, I 1, TTM.depIdAuth, B depInfoBytes])
      , TTM.dataRefIn (refAt 0xd9 6) (List (TTM.mkBranch64Steps nDepS))
      , TTM.dataRefIn (refAt 0xd9 7) (List [B depProjKey, B baseOutDescAt3])
      , TTM.dataRefIn (refAt 0xd9 8) (List (TTM.mkBranch64Steps nDepP))
      ]
    depMkEv tx =
      let idx = refIdxOf tx
          tpT = mkTailProofTree 0 idx (refAt 0xd9 1) [refAt 0xd9 2]
          e2T = mkTailProofTree 0 idx (refAt 0xd9 3) [refAt 0xd9 4]
          smT = mkTailProofTree 0 idx (refAt 0xd9 5) [refAt 0xd9 6]
          prT = mkTailProofTree 0 idx (refAt 0xd9 7) [refAt 0xd9 8]
          faultT = sdcConstr 4 (sdcListItems [sdcConstr 3 (sdcListItems [tpT, e2T, smT, prT])])
       in sdcStruct (sdcConstr 0 (sdcListParts [sdcRef (idx (refAt 0xd9 0)), sdcListItems [faultT]]))
    stDep_6 = TTM.initialStateStructuredD 1 commitDep
    stDep_0 = TTM.updateStateD stDep_6 [(1, I 0)]
    outHashDep = blake256 TTM.baseOutCbor
    stDep_2 = TTM.updateStateD stDep_0 [(1, I 2), (6, I 1), (7, B outHashDep), (9, B depPreRoot), (17, I 3), (18, B (serialise depComm)), (19, I 0)]
    stDep_4 = TTM.updateStateD stDep_6 [(1, I 4), (6, I 1), (7, B outHashDep), (8, I 0), (9, B depPreRoot), (16, B baseOutDescAt3), (17, I 3)]
    stDep_5 = TTM.updateStateD stDep_4 [(1, I 5), (7, B ""), (8, I 1), (9, B depPostRoot), (10, Constr 0 [List []]), (11, B ""), (12, B ""), (13, I 0), (14, I 0), (15, none), (16, B "")]

    (txDepPh6, runsDepPh6) =
      stepRun
        nmDep
        depRefs
        stDep_6
        TTM.ownHash
        stDep_0
        "fraud_proofs/transition_trace/deposit_v1.main.spend"
        depV1Params
        (\tx -> Constr 1 [TTM.mkYieldArgsCarrierD (ownInIdx tx) 0 0 0 [] (depMkEv tx) [] 0 none none none])

    yHashDepProj = bytes 28 0xe5
    yCredDepProj = ScriptCredential (ScriptHash (toBuiltin yHashDepProj))
    txDepPh0Base =
      emptyTx
        { inputs = [TTM.threadInAt TTM.dispatcherHash nmDep (stepDatum (some stDep_0))]
        , referenceInputs = [TTM.hubRefIn, depOrderIn, TTM.yieldRefIn depositProjectionRole yHashDepProj] <> depRefs
        , outputs = [TTM.threadOutAt TTM.dispatcherHash nmDep (stepDatum (some stDep_2))]
        , signatories = [prover]
        , validRange = TTM.closedRange (TTM.hdrEnd + 100) (TTM.hdrEnd + 500)
        , withdrawals = [(yCredDepProj, 0)]
        }
    redDepPh0 = Constr 1 [TTM.mkYieldArgsCarrierD (ownInIdx txDepPh0Base) 0 (refIdxOf txDepPh0Base TTM.hubRef) 0 [refIdxOf txDepPh0Base TTM.yieldRef] (depMkEv txDepPh0Base) [] (refIdxOf txDepPh0Base TTM.histRef) none none none]
    txDepPh0 = txDepPh0Base {redeemers = [(Spending ownRef, redDepPh0), (Rewarding yCredDepProj, B outHashDep)]}
    runsDepPh0 =
      [ ScriptRun "fraud_proofs/transition_trace/deposit_v1.main.spend" depV1Params (spendingContext txDepPh0 ownRef)
      , ScriptRun "fraud_proofs/transition_trace/deposit_yields.projection.withdraw" depProjParams (rewardingContext txDepPh0 yCredDepProj)
      ]

    yHashDepRep = bytes 28 0xe6
    yCredDepRep = ScriptCredential (ScriptHash (toBuiltin yHashDepRep))
    txDepPh4Base =
      emptyTx
        { inputs = [TTM.threadInAt TTM.dispatcherHash nmDep (stepDatum (some stDep_4))]
        , referenceInputs = TTM.yieldRefIn depositReplayRole yHashDepRep : depRefs
        , outputs = [TTM.threadOutAt TTM.dispatcherHash nmDep (stepDatum (some stDep_5))]
        , signatories = [prover]
        , withdrawals = [(yCredDepRep, 0)]
        }
    redDepPh4 = Constr 1 [TTM.mkYieldArgsCarrierD (ownInIdx txDepPh4Base) 0 0 0 [refIdxOf txDepPh4Base TTM.yieldRef] (depMkEv txDepPh4Base) [] 0 none none none]
    txDepPh4 = txDepPh4Base {redeemers = [(Spending ownRef, redDepPh4), (Rewarding yCredDepRep, I 0)]}
    runsDepPh4 =
      [ ScriptRun "fraud_proofs/transition_trace/deposit_v1.main.spend" depV1Params (spendingContext txDepPh4 ownRef)
      , ScriptRun "fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay.withdraw" dispParam (rewardingContext txDepPh4 yCredDepRep)
      ]

-- =============================================================================
-- #49 & #50: fabricated_deposit & fabricated_withdrawal (Arm 1 + mpf_chunked_verify)
-- =============================================================================

mkFabricatedHeader :: Bool -> ByteString -> Data
mkFabricatedHeader isWdr phas =
  let cRoot = SF.countedRoot (if isWdr then 0 else 3) phas 1
      wRoot = if isWdr then cRoot else SF.emptyRoot
      dRoot = if isWdr then SF.emptyRoot else cRoot
   in Constr
        0
        [ B SF.emptyRoot, B SF.emptyRoot, B wRoot, B SF.emptyRoot, B SF.emptyRoot, B dRoot
        , B SF.emptyRoot, B SF.emptyRoot, B SF.emptyRoot
        , I (if isWdr then 1 else 0), I 0, I 0, I (if isWdr then 0 else 1)
        , I 1, I 1, I 0, I 1_000, I 2_000, I 10, I 0, I 44, I 155_381, I 0
        , B (SF.hash28 0x00), B (SF.hash28 0x01), I 1
        ]

mkFabricatedArm1Chunked ::
  Bool ->
  Int ->
  ByteString ->
  ByteString ->
  (Tx, [ScriptRun])
mkFabricatedArm1Chunked isWdr seed rawBytes expectedHash =
  let catId = if isWdr then fabricatedWithdrawalCategoryId else fabricatedDepositCategoryId
      title =
        if isWdr
          then "fraud_proofs/fabricated_withdrawal/step_01.main.spend"
          else "fraud_proofs/fabricated_deposit/step_01.main.spend"
      keyD = Constr 0 [B (bytes 32 0x71), I 0]
      keyBytes = serialise keyD
      ns = mkBranch64Neighbors seed
      phasRoot = mkBranch64Root keyBytes rawBytes ns
      hdr = mkFabricatedHeader isWdr phasRoot
      hHash = SF.blake224 (serialise hdr)
      tName = catId <> hHash
      valChunks = splitBy 4_000 rawBytes
      valChunkRefs = [refAt 0x62 i | i <- [0 .. toInteger (length valChunks) - 1]]
      valChunkIns = [dataRefIn 0x62 i (B c) | (i, c) <- zip [0 ..] valChunks]
      (mpfIns, mpfIdxs, mpfRed, mpfRun) = mkChunkedMpfBundle 0x72 phasRoot keyBytes rawBytes ns
      sqIn = TxInInfo SF.blockRef (TTM.sqNodeOut SF.sqHash hdr 2_000 none)
      outSt = Constr 0 [B SF.sqHash, B hHash, I 1_000, I 2_000, I 2_000, keyD, B expectedHash]
      tx0 =
        emptyTx
          { inputs = [SF.threadIn tName (stepDatum none)]
          , referenceInputs = [hubRefInStd SF.hubHash SF.sqHash, sqIn] <> valChunkIns <> mpfIns
          , outputs = [SF.nextOut SF.nextHash tName (stepDatum (some outSt))]
          , signatories = [prover]
          , validRange = closedRange 2_001 2_002
          , withdrawals = [(chunkVerifyCred, 0)]
          }
      red =
        Constr
          1
          [ Constr
              1
              [ I (ownInIdx tx0)
              , I (outIdxOf (SF.scriptAddress SF.nextHash) tx0)
              , I (refIdxOf tx0 SF.hubRef)
              , I (refIdxOf tx0 SF.blockRef)
              , keyD
              , Constr 1 [List [I (refIdxOf tx0 r) | r <- valChunkRefs]]
              , Constr 0 [B phasRoot, Constr 1 [Constr 0 [List (mpfIdxs tx0)]]]
              ]
          ]
      tx = tx0 {redeemers = [(Spending ownRef, red), mpfRed tx0]}
      params = [B SF.nextHash, B (SF.symbolBytes SF.threadCs), B SF.hubHash]
   in (tx, [ScriptRun title params (spendingContext tx ownRef), mpfRun tx])

mkFabricatedArm1RefInline ::
  Bool ->
  Int ->
  Data ->
  ByteString ->
  (Tx, [ScriptRun])
mkFabricatedArm1RefInline isWdr seed valData expectedHash =
  let catId = if isWdr then fabricatedWithdrawalCategoryId else fabricatedDepositCategoryId
      title =
        if isWdr
          then "fraud_proofs/fabricated_withdrawal/step_01.main.spend"
          else "fraud_proofs/fabricated_deposit/step_01.main.spend"
      keyD = Constr 0 [B (bytes 32 0x72), I 1]
      keyBytes = serialise keyD
      rawBytes = serialise valData
      ns = mkBranch64Neighbors seed
      phasRoot = mkBranch64Root keyBytes rawBytes ns
      hdr = mkFabricatedHeader isWdr phasRoot
      hHash = SF.blake224 (serialise hdr)
      tName = catId <> hHash
      dRef = refAt 0x65 0
      (mpfIns, mpfIdxs, mpfRed, mpfRun) = mkChunkedMpfBundle 0x75 phasRoot keyBytes rawBytes ns
      sqIn = TxInInfo SF.blockRef (TTM.sqNodeOut SF.sqHash hdr 2_000 none)
      outSt = Constr 0 [B SF.sqHash, B hHash, I 1_000, I 2_000, I 2_000, keyD, B expectedHash]
      tx0 =
        emptyTx
          { inputs = [SF.threadIn tName (stepDatum none)]
          , referenceInputs = [hubRefInStd SF.hubHash SF.sqHash, sqIn, dataRefIn 0x65 0 valData] <> mpfIns
          , outputs = [SF.nextOut SF.nextHash tName (stepDatum (some outSt))]
          , signatories = [prover]
          , validRange = closedRange 2_001 2_002
          , withdrawals = [(chunkVerifyCred, 0)]
          }
      red =
        Constr
          1
          [ Constr
              1
              [ I (ownInIdx tx0)
              , I (outIdxOf (SF.scriptAddress SF.nextHash) tx0)
              , I (refIdxOf tx0 SF.hubRef)
              , I (refIdxOf tx0 SF.blockRef)
              , keyD
              , Constr 2 [I (refIdxOf tx0 dRef)]
              , Constr 0 [B phasRoot, Constr 1 [Constr 0 [List (mpfIdxs tx0)]]]
              ]
          ]
      tx = tx0 {redeemers = [(Spending ownRef, red), mpfRed tx0]}
      params = [B SF.nextHash, B (SF.symbolBytes SF.threadCs), B SF.hubHash]
   in (tx, [ScriptRun title params (spendingContext tx ownRef), mpfRun tx])

-- | 512-node ~15,000 B Plutus Data value (exceeds 5,000 B event cap -> sentinel "").
plutusData512Nodes15KB :: Data
plutusData512Nodes15KB = List [B (bytes 27 (fromIntegral (i `mod` 251 + 1))) | i <- [0 .. 510 :: Int]]

fabricatedDepositMatrix :: TestTree
fabricatedDepositMatrix =
  testGroup
    "#49 fabricated_deposit"
    [ runMatrixCase "fabricated_deposit" "DirA" "step_01 (Arm 1 RefChunkValueBytes): 16,385 B oversized + 64-depth Branch MPF (+ verifier)" txOver runsOver
    , runMatrixCase "fabricated_deposit" "DirA" "step_01 (Arm 1 RefInlineData): 15,000 B 512-node Data + 64-depth Branch MPF (+ verifier)" tx512 runs512
    ]
  where
    (txOver, runsOver) = mkFabricatedArm1Chunked False 0x49 (bytes 16_385 0xde) ""
    (tx512, runs512) = mkFabricatedArm1RefInline False 0x4a plutusData512Nodes15KB (blake256 (serialise plutusData512Nodes15KB))

fabricatedWithdrawalMatrix :: TestTree
fabricatedWithdrawalMatrix =
  testGroup
    "#50 fabricated_withdrawal"
    [ runMatrixCase "fabricated_withdrawal" "DirA" "step_01 (Arm 1 RefChunkValueBytes): 16,385 B oversized + 64-depth Branch MPF (+ verifier)" txOver runsOver
    , runMatrixCase "fabricated_withdrawal" "DirA" "step_01 (Arm 1 RefInlineData): 15,000 B 512-node Data + 64-depth Branch MPF (+ verifier)" tx512 runs512
    , runMatrixCase "fabricated_withdrawal" "DirA" "step_01 (Arm 1 RefInlineData): 100-policy canonical WithdrawalInfo + 64-depth MPF (+ verifier)" txUnder runsUnder
    ]
  where
    (txOver, runsOver) = mkFabricatedArm1Chunked True 0x50 (bytes 16_385 0xfa) ""
    (tx512, runs512) = mkFabricatedArm1RefInline True 0x51 plutusData512Nodes15KB ""
    -- 100-policy canonical WithdrawalInfo (~3,700 B) exercising full canonical shape validation + double serialiseData!
    bodyUnder =
      Constr
        0
        [ Constr 0 [B (bytes 32 0x01), I 0]
        , B (SF.hash28 0xaa)
        , Map [(B p, Map [(B "a", I 1)]) | p <- distinctHash28s 0x81 100]
        , toData (Address (PubKeyCredential (PubKeyHash (toBuiltin (SF.hash28 0x2b)))) Nothing)
        , Constr 0 []
        ]
    sigUnder = List [B (bytes 32 0xad), B (bytes 64 0xbe)]
    infoUnder = Constr 0 [bodyUnder, sigUnder, Constr 0 []]
    expectedHashUnder = blake256 (serialise (Constr 0 [bodyUnder, sigUnder]))
    (txUnder, runsUnder) = mkFabricatedArm1RefInline True 0x52 infoUnder expectedHashUnder

-- =============================================================================
-- #51: withdrawal_mistag (Dir A + Dir B on 64-depth Branch MPF + max 100-policy WithdrawalInfo)
-- =============================================================================

withdrawalMistagMatrix :: TestTree
withdrawalMistagMatrix =
  testGroup
    "#51 withdrawal_mistag"
    [ runMatrixCase "withdrawal_mistag" "DirA" "step_01: 64-depth Branch MPF + 100-policy WithdrawalInfo via StructuredDataCarriage" txS1 runsS1
    , runMatrixCase "withdrawal_mistag" "DirA" "step_02: 2x 64-depth Branch MPF (event_to_step + trace) + 100-policy WithdrawalInfo via SDC" txS2 runsS2
    , runMatrixCase "withdrawal_mistag" "DirA" "step_03: 64-depth Branch MPF (pre_utxos_root) + Ed25519 verify on 100-policy WithdrawalInfo" txS3 runsS3
    , runMatrixCase "withdrawal_mistag" "DirB" "step_04: max 100 distinct policies (reverse bridged order -> merge sort + 100x blake2b_224 + MMR)" txS4 runsS4
    , runMatrixCase "withdrawal_mistag" "DirA" "step_05: finalize withdrawal_mistag (+ mints)" txS5 runsS5
    ]
  where
    cat4 = [0x00, 0x00, 0x00, 0x14]
    wVk = SF.hex "2152f8d19b791d24453242e15f2eab6cb7cffa7b6a5ed30097960e069881db12"
    wVkh = SF.hex "93c191b1094746961f6f00fba27f3d8eff6a66490baf806d4e179fd8"
    wSigBad = bytes 64 0x99
    wOutRef = Constr 0 [B (bytes 32 0x01), I 0]
    l1EntAddr = Constr 0 [Constr 0 [B wVkh], Constr 1 []]

    -- Build 100 distinct L1 policies; order them in ASCENDING bridged-hash order in Map so pscanL2Value reverses them into DESCENDING order!
    pols100Raw = distinctHash28s 0x81 100
    pols100WithBridged =
      sortOn
        snd
        [(p, fromMaybe (error "l2Policy") (l2Policy p)) | p <- pols100Raw]
    l2Val100 =
      Map $
        (B "", Map [(B "", I 20_000_000)])
          : [(B p, Map [(B "a", I 1)]) | (p, _) <- pols100WithBridged]
    body100 = Constr 0 [wOutRef, B wVkh, l2Val100, l1EntAddr, Constr 0 []]
    info100 = Constr 0 [body100, List [B wVk, B wSigBad], Constr 0 []]
    info100Hash = blake256 (serialise info100)
    body100Hash = blake256 (serialise body100)

    -- Matching L2 LedgerOutputCommitmentV1 descriptor for the 100 bridged assets (sorted ascending by bridgedPol)
    l2Assets100 = [(bp <> "a", 1 :: Integer) | (_, bp) <- pols100WithBridged]
    (desc100Cbor, valSize100, cnt100, front100) =
      let out = Output (Addr False 0 (False, wVkh) Nothing) 20_000_000 l2Assets100 Nothing Nothing
          outCbor = encodeOutput out
          zSum = Summary nullHash32 0 0
          desc = case assembleM 0 out outCbor zSum zSum zSum of
            Just (Just d) -> d
            _ -> error "Slice4.withdrawalMistag: assembleM failed"
          cbor = fromMaybe (error "Slice4.withdrawalMistag: encodeDesc failed") (encodeDesc desc)
       in (cbor, desc.dValueSize, desc.dAssetCount, desc.dFrontier)

    -- 1. step_01: 64-depth Branch MPF + 100-policy WithdrawalInfo via StructuredDataCarriage
    nS1 = mkBranch64Neighbors 0x61
    wPhas64 = mkBranch64Root (serialise wOutRef) (serialise info100) nS1
    wRoot64 = SF.countedRoot 0 wPhas64 1
    evRootDummy = bytes 32 0x71
    trRootDummy = bytes 32 0x72
    hdrS1 =
      Constr
        0
        [ B SF.emptyRoot, B SF.emptyRoot, B wRoot64, B SF.emptyRoot, B SF.emptyRoot, B SF.emptyRoot
        , B trRootDummy, B evRootDummy, B SF.emptyRoot
        , I 1, I 0, I 0, I 0, I 1, I 1, I 0
        , I 1_000, I 2_000, I 10, I 0, I 44, I 155_381, I 0
        , B (SF.hash28 0x00), B (SF.hash28 0x01), I 1
        ]
    hhS1 = SF.blake224 (serialise hdrS1)
    tNameS1 = BS.pack cat4 <> hhS1
    rS1Meta = refAt 0x66 0
    rS1Val = refAt 0x66 1
    rS1Prf = refAt 0x66 2
    s1Refs =
      [ hubRefInStd SF.hubHash SF.sqHash
      , blockRefInStd SF.sqHash hdrS1
      , dataRefIn 0x66 0 (List [Constr 0 [], B wRoot64, B wPhas64, I 1, wOutRef])
      , dataRefIn 0x66 1 info100
      , dataRefIn 0x66 2 (List (mkBranchSteps nS1))
      ]
    s1Out = Constr 0 [B hhS1, wOutRef, B info100Hash, SF.boolD True, B evRootDummy, I 1, B trRootDummy, I 1]
    txS1Base =
      emptyTx
        { inputs = [SF.threadIn tNameS1 (stepDatum none)]
        , referenceInputs = s1Refs
        , outputs = [SF.nextOut SF.nextHash tNameS1 (stepDatum (some s1Out))]
        , signatories = [prover]
        }
    evS1 =
      let wMemT = sdcConstr 0 (sdcListParts [sdcRef (refIdxOf txS1Base rS1Meta), sdcListItems [sdcRef (refIdxOf txS1Base rS1Val), sdcRef (refIdxOf txS1Base rS1Prf)]])
       in sdcStruct (sdcConstr 0 (sdcListItems [wMemT]))
    txS1 = txS1Base {redeemers = [(Spending ownRef, Constr 1 [Constr 0 [I (ownInIdx txS1Base), I (outIdxOf (SF.scriptAddress SF.nextHash) txS1Base), I (refIdxOf txS1Base SF.hubRef), I (refIdxOf txS1Base SF.blockRef), evS1]])]}
    runsS1 = [ScriptRun "fraud_proofs/withdrawal_mistag/step_01.main.spend" (SF.step1Params SF.threadCs) (spendingContext txS1 ownRef)]

    -- 2. step_02: 2x 64-depth Branch MPF (event_to_step + transition_trace) + 100-policy WithdrawalInfo via SDC
    preRootS2 = bytes 32 0x11
    evKeyS2 = Constr 0 [wOutRef]
    evValS2 = Constr 0 [I 0, Constr 0 []]
    trValS2 = Constr 0 [I 1, I 0, evKeyS2, Constr 0 [], B preRootS2, B (bytes 32 0x22), I 0, I 0]
    nS2E = mkBranch64Neighbors 0x62
    nS2T = mkBranch64Neighbors 0x63
    evPhasS2 = mkBranch64Root (serialise evKeyS2) (serialise evValS2) nS2E
    trPhasS2 = mkBranch64Root (serialise (I 0)) (serialise trValS2) nS2T
    evRootS2 = SF.countedRoot 5 evPhasS2 1
    trRootS2 = SF.countedRoot 4 trPhasS2 1
    s2In = Constr 0 [B hhS1, wOutRef, B info100Hash, SF.boolD True, B evRootS2, I 1, B trRootS2, I 1]
    s2Out = Constr 0 [B hhS1, wOutRef, B info100Hash, SF.boolD True, B preRootS2]
    s2Refs =
      [ dataRefIn 0x67 0 info100
      , dataRefIn 0x67 1 (List [Constr 5 [], B evRootS2, B evPhasS2, I 1, evKeyS2, evValS2])
      , dataRefIn 0x67 2 (List (mkBranchSteps nS2E))
      , dataRefIn 0x67 3 (List [Constr 4 [], B trRootS2, B trPhasS2, I 1, I 0, trValS2])
      , dataRefIn 0x67 4 (List (mkBranchSteps nS2T))
      ]
    s2Params = [B SF.nextHash, B (SF.symbolBytes SF.threadCs)]
    (txS2, runsS2) =
      stepRun
        tNameS1
        s2Refs
        s2In
        SF.nextHash
        s2Out
        "fraud_proofs/withdrawal_mistag/step_02.main.spend"
        s2Params
        ( \tx ->
            let idx = refIdxOf tx
                evT = sdcConstr 0 (sdcListParts [sdcRef (idx (refAt 0x67 1)), sdcListItems [sdcRef (idx (refAt 0x67 2))]])
                trT = sdcConstr 0 (sdcListParts [sdcRef (idx (refAt 0x67 3)), sdcListItems [sdcRef (idx (refAt 0x67 4))]])
                payT = sdcStruct (sdcConstr 0 (sdcListItems [sdcRef (idx (refAt 0x67 0)), evT, trT]))
             in Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.nextHash) tx), payT]]
        )

    -- 3. step_03: 64-depth Branch MPF (pre_utxos_root) + Ed25519 verify on 100-policy WithdrawalInfo via SDC
    inKeyS3 = SF.inputItem (bytes 32 0x01) 0
    nS3 = mkBranch64Neighbors 0x64
    preRootS3 = mkBranch64Root inKeyS3 desc100Cbor nS3
    s3In = Constr 0 [B hhS1, wOutRef, B info100Hash, SF.boolD True, B preRootS3]
    s3Out = Constr 0 [B hhS1, wOutRef, B body100Hash, SF.boolD True, SF.boolD True, SF.boolD False, I valSize100, I 20_000_000, I cnt100, B front100]
    s3Refs =
      [ dataRefIn 0x68 0 info100
      , dataRefIn 0x68 1 (B desc100Cbor)
      , dataRefIn 0x68 2 (List (mkBranchSteps nS3))
      ]
    (txS3, runsS3) =
      stepRun
        tNameS1
        s3Refs
        s3In
        SF.nextHash
        s3Out
        "fraud_proofs/withdrawal_mistag/step_03.main.spend"
        s2Params
        ( \tx ->
            let idx = refIdxOf tx
                evPres = sdcConstr 0 (sdcListItems [sdcRef (idx (refAt 0x68 1)), sdcRef (idx (refAt 0x68 2))])
                payT = sdcStruct (sdcConstr 0 (sdcListItems [sdcRef (idx (refAt 0x68 0)), evPres]))
             in Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.nextHash) tx), payT]]
        )

    -- 4. step_04 (Dir B): max 100 distinct policies (claimed=False, actual=True) via SDC
    exactBytes100 = 34 + valSize100
    reqLove100 = preprodTesting.coinsPerUtxoByte * (160 + exactBytes100)
    s4In = Constr 0 [B hhS1, wOutRef, B body100Hash, SF.boolD False, SF.boolD True, SF.boolD True, I valSize100, I 20_000_000, I cnt100, B front100]
    s4Out = Constr 0 [B hhS1, wOutRef, SF.boolD False, SF.boolD True, I exactBytes100, I reqLove100]
    s4Refs = [dataRefIn 0x69 0 (Constr 0 [body100])]
    (txS4, runsS4) =
      stepRun
        tNameS1
        s4Refs
        s4In
        SF.nextHash
        s4Out
        "fraud_proofs/withdrawal_mistag/step_04.main.spend"
        s2Params
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.nextHash) tx), sdcStruct (sdcRef (refIdxOf tx (refAt 0x69 0)))]])

    -- 5. step_05: finalize withdrawal_mistag (+ mints)
    s5Params = [B (SF.symbolBytes roles.threadPolicy), B (SF.symbolBytes roles.proofPolicy), toData roles.proofAddress]
    (txS5, runsS5) =
      finalizeRun
        tNameS1
        s4Out
        []
        []
        []
        "fraud_proofs/withdrawal_mistag/step_05.main.spend"
        s5Params
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf roles.proofAddress tx), I (redIdxOf tx (Minting roles.proofPolicy))]])
        []

-- =============================================================================
-- #52: double_withdraw (Arm 1 StructuredEvidence on 2x 64-depth Branch MPF + oversized WithdrawalInfo)
-- =============================================================================

oversizedWithdrawalInfo :: Data -> Word8 -> Data
oversizedWithdrawalInfo l2OutRef salt =
  Constr
    0
    [ Constr
        0
        [ l2OutRef
        , B (SF.hash28 salt)
        , Map [(B (bytes 28 (fromIntegral i)), Map [(B ("asset-" <> be 2 (toInteger i)), I (toInteger (i + 1)))]) | i <- [0 :: Int .. 149]]
        , toData (Address (PubKeyCredential (PubKeyHash (toBuiltin (SF.hash28 0x2b)))) Nothing)
        , Constr 0 []
        ]
    , List [B (bytes 32 0xad), B (bytes 64 0xbe)]
    , Constr 0 []
    ]

structuredMemCarriage4 :: Integer -> Integer -> Integer -> Integer -> Data
structuredMemCarriage4 rMeta rVal rP1 rP2 =
  sdcStruct $
    sdcConstr
      0
      ( sdcListParts
          [ sdcRef rMeta
          , sdcListItems
              [ sdcRef rVal
              , sdcListParts [sdcRef rP1, sdcRef rP2]
              ]
          ]
      )

doubleWithdrawMatrix :: TestTree
doubleWithdrawMatrix =
  testGroup
    "#52 double_withdraw"
    [ runMatrixCase "double_withdraw" "DirA" "step_01: StructuredEvidence 64-depth Branch MPF + 150-asset (~10 KB) WithdrawalInfo" txS1 runsS1
    , runMatrixCase "double_withdraw" "DirA" "step_02: StructuredEvidence 2nd 64-depth Branch MPF + 150-asset WithdrawalInfo (+ mints)" txS2 runsS2
    ]
  where
    sharedL2OutRef = Constr 0 [B (bytes 32 0x7e), I 1]
    firstId = Constr 0 [B (bytes 32 0x8b), I 2]
    secondId = Constr 0 [B (bytes 32 0xc4), I 1]
    v1 = oversizedWithdrawalInfo sharedL2OutRef 0x9c
    v2 = oversizedWithdrawalInfo sharedL2OutRef 0x9d
    (phas64, steps1, steps2) = mkTwoLeafBranch64 (serialise firstId, serialise v1) 0x81 (serialise secondId, serialise v2) 0x82
    wRoot64 = SF.countedRoot 0 phas64 64
    hdr =
      Constr
        0
        [ B (bytes 32 0x31), B (bytes 32 0x31), B wRoot64
        , B (bytes 32 0x31), B (bytes 32 0x31), B (bytes 32 0x31), B (bytes 32 0x31), B (bytes 32 0x31), B (bytes 32 0x31)
        , I 64, I 0, I 1, I 0, I 65, I 65, I 0, I 1_699_999_999_000, I 1_700_000_000_000, I 7, I 0, I 44, I 155_381, I 0
        , B (SF.hash28 0x0a), B (SF.hash28 0x0c), I 1
        ]
    hh = SF.blake224 (serialise hdr)
    tName = BS.pack [0, 0, 0, 3] <> hh
    baseHdrRefs = [hubRefInStd SF.hubHash SF.sqHash, blockRefInStd SF.sqHash hdr]

    refs1 =
      [ dataRefIn 0x71 0 (List [Constr 0 [], B wRoot64, B phas64, I 64, firstId])
      , dataRefIn 0x71 1 v1
      , dataRefIn 0x71 2 (List (take 32 steps1))
      , dataRefIn 0x71 3 (List (drop 32 steps1))
      ]
    refs2 =
      [ dataRefIn 0x72 0 (List [Constr 0 [], B wRoot64, B phas64, I 64, secondId])
      , dataRefIn 0x72 1 v2
      , dataRefIn 0x72 2 (List (take 32 steps2))
      , dataRefIn 0x72 3 (List (drop 32 steps2))
      ]
    st1 = Constr 0 [B hh, firstId, sharedL2OutRef]

    -- step_01
    txS1Base =
      emptyTx
        { inputs = [SF.threadIn tName (stepDatum none)]
        , referenceInputs = baseHdrRefs <> refs1
        , outputs = [SF.nextOut SF.nextHash tName (stepDatum (some st1))]
        , signatories = [prover]
        }
    carr1 =
      structuredMemCarriage4
        (refIdxOf txS1Base (refAt 0x71 0))
        (refIdxOf txS1Base (refAt 0x71 1))
        (refIdxOf txS1Base (refAt 0x71 2))
        (refIdxOf txS1Base (refAt 0x71 3))
    txS1 = txS1Base {redeemers = [(Spending ownRef, Constr 1 [Constr 0 [I (ownInIdx txS1Base), I (outIdxOf (SF.scriptAddress SF.nextHash) txS1Base), I (refIdxOf txS1Base SF.hubRef), I (refIdxOf txS1Base SF.blockRef), carr1]])]}
    runsS1 = [ScriptRun "fraud_proofs/double_withdraw/step_01.main.spend" (SF.step1Params SF.threadCs) (spendingContext txS1 ownRef)]

    -- step_02 (+ mints)
    s2Params = [B (SF.symbolBytes roles.proofPolicy), toData roles.proofAddress, B (SF.symbolBytes roles.threadPolicy), B SF.hubHash]
    (txS2, runsS2) =
      finalizeRun
        tName
        st1
        (baseHdrRefs <> refs2)
        []
        []
        "fraud_proofs/double_withdraw/step_02.main.spend"
        s2Params
        ( \tx ->
            let carr2 =
                  structuredMemCarriage4
                    (refIdxOf tx (refAt 0x72 0))
                    (refIdxOf tx (refAt 0x72 1))
                    (refIdxOf tx (refAt 0x72 2))
                    (refIdxOf tx (refAt 0x72 3))
             in Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf roles.proofAddress tx), I (redIdxOf tx (Minting roles.proofPolicy)), I (refIdxOf tx SF.hubRef), I (refIdxOf tx SF.blockRef), carr2]]
        )
        []

-- =============================================================================
-- #53 & #54: withdrawn_input & withdrawn_reference_input
-- =============================================================================

mkWithdrawnFamilyMatrix :: String -> String -> Int -> Int -> TestTree
mkWithdrawnFamilyMatrix famLabel famSlug fieldIdx seedBase =
  testGroup
    famLabel
    [ runMatrixCase famSlug "DirA" "step_01: 64-depth Branch MPF via mpf_chunked_verify (+ verifier)" txS1 runsS1
    , runMatrixCase famSlug "DirA" ("step_02: 819 " <> (if fieldIdx == 0 then "spend" else "reference") <> " inputs Tier-3 (index 818)") txS2 runsS2
    , runMatrixCase famSlug "DirA" "step_03: StructuredEvidence 64-depth Branch MPF + 150-asset WithdrawalInfo (+ mints)" txS3 runsS3
    ]
  where
    prefix = "fraud_proofs/" <> T.pack famSlug <> "/"
    tf =
      if fieldIdx == 0
        then SF.mkTxFixture SF.baseBody {SF.bInputs = maxSpendInputs819}
        else SF.mkTxFixture SF.baseBody {SF.bRefInputs = maxSpendInputs819}
    (refs819, mkCarr819) = mkTier3Field tf (toInteger fieldIdx)

    -- 64-depth Branch MPF for withdrawals_root (step_03)
    badTxId = bytes 30 0x11 <> be 2 818
    badOutIdx = (818 :: Integer) `mod` 64
    wdrId = Constr 0 [B (bytes 32 0x42), I 0]
    wdrInfoBig = oversizedWithdrawalInfo (Constr 0 [B badTxId, I badOutIdx]) 0xb0
    nWdr = mkBranch64Neighbors (seedBase + 1)
    wdrPhas64 = mkBranch64Root (serialise wdrId) (serialise wdrInfoBig) nWdr
    wdrRoot64 = SF.countedRoot 0 wdrPhas64 64

    -- 64-depth Branch MPF for transactions_root (step_01 + mpf_chunked_verify)
    nTx = mkBranch64Neighbors seedBase
    txPhas64 = mkBranch64Root tf.tfTxId tf.tfNormalSource nTx
    txCounted64 = SF.countedRoot 2 txPhas64 64
    hdr =
      Constr
        0
        [ B (bytes 32 0x31), B (bytes 32 0x31), B wdrRoot64, B (bytes 32 0x31), B txCounted64
        , B (bytes 32 0x31), B (bytes 32 0x31), B (bytes 32 0x31), B (bytes 32 0x31)
        , I 64, I 0, I 64, I 0, I 128, I 128, I 0, I 1_699_999_999_000, I 1_700_000_000_000, I 7, I 0, I 44, I 155_381, I 0
        , B (SF.hash28 0x0a), B (SF.hash28 0x0c), I 1
        ]
    hh = SF.blake224 (serialise hdr)
    tName = BS.pack [0, 0, 0, if fieldIdx == 0 then 5 else 6] <> hh

    -- step_01 (+ mpf_chunked_verify)
    stS2 = Constr 0 [B tf.tfTxId, B wdrRoot64, I 64]
    (mpfIns1, mpfIdxs1, mpfRed1, mpfRun1) = mkChunkedMpfBundle 0x73 txPhas64 tf.tfTxId tf.tfNormalSource nTx
    txS1Base =
      emptyTx
        { inputs = [SF.threadIn tName (stepDatum none)]
        , referenceInputs = [hubRefInStd SF.hubHash SF.sqHash, blockRefInStd SF.sqHash hdr] <> mpfIns1
        , outputs = [SF.nextOut SF.nextHash tName (stepDatum (some stS2))]
        , signatories = [prover]
        , withdrawals = [(chunkVerifyCred, 0)]
        }
    redS1 =
      Constr
        1
        [ Constr
            1
            [ Constr
                0
                [ I (ownInIdx txS1Base)
                , I (outIdxOf (SF.scriptAddress SF.nextHash) txS1Base)
                , I (refIdxOf txS1Base SF.hubRef)
                , I (refIdxOf txS1Base SF.blockRef)
                , B tf.tfTxId
                , B tf.tfNormalSource
                , B txPhas64
                , List (mpfIdxs1 txS1Base)
                ]
            ]
        ]
    txS1 = txS1Base {redeemers = [(Spending ownRef, redS1), mpfRed1 txS1Base]}
    runsS1 =
      [ ScriptRun (prefix <> "step_01.main.spend") (SF.step1Params SF.threadCs) (spendingContext txS1 ownRef)
      , mpfRun1 txS1
      ]

    -- step_02 (819 inputs Tier-3, index 818)
    stS3 = Constr 0 [Constr 0 [B badTxId, I badOutIdx], B wdrRoot64, I 64]
    (txS2, runsS2) =
      stepRun
        tName
        refs819
        stS2
        SF.nextHash
        stS3
        (prefix <> "step_02.main.spend")
        [B SF.nextHash, B (SF.symbolBytes SF.threadCs), B SF.fpPolicy]
        (\tx -> Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf (SF.scriptAddress SF.nextHash) tx), SF.bodyOpening tf.tfCompactNormal (mkCarr819 tx), I 818]])

    -- step_03 (StructuredEvidence 64-depth Branch MPF + oversized WithdrawalInfo + mints)
    wSteps = mkBranchSteps nWdr
    s3Refs =
      [ dataRefIn 0x70 0 (List [Constr 0 [], B wdrRoot64, B wdrPhas64, I 64, wdrId])
      , dataRefIn 0x70 1 wdrInfoBig
      , dataRefIn 0x70 2 (List (take 32 wSteps))
      , dataRefIn 0x70 3 (List (drop 32 wSteps))
      ]
    s3Params = [B (SF.symbolBytes roles.proofPolicy), toData roles.proofAddress, B (SF.symbolBytes roles.threadPolicy)]
    (txS3, runsS3) =
      finalizeRun
        tName
        stS3
        s3Refs
        []
        []
        (prefix <> "step_03.main.spend")
        s3Params
        ( \tx ->
            let carr =
                  structuredMemCarriage4
                    (refIdxOf tx (refAt 0x70 0))
                    (refIdxOf tx (refAt 0x70 1))
                    (refIdxOf tx (refAt 0x70 2))
                    (refIdxOf tx (refAt 0x70 3))
             in Constr 1 [Constr 0 [I (ownInIdx tx), I (outIdxOf roles.proofAddress tx), I (redIdxOf tx (Minting roles.proofPolicy)), carr]]
        )
        []

withdrawnInputMatrix :: TestTree
withdrawnInputMatrix =
  mkWithdrawnFamilyMatrix "#53 withdrawn_input" "withdrawn_input" 0 0x95

withdrawnReferenceInputMatrix :: TestTree
withdrawnReferenceInputMatrix =
  mkWithdrawnFamilyMatrix "#54 withdrawn_reference_input" "withdrawn_reference_input" 1 0x97
